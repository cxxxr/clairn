;;;; The parts of the DOM Standard beside the tree itself: traversal
;;;; (NodeFilter, TreeWalker, NodeIterator), aborting (AbortController,
;;;; AbortSignal), and DOMParser / XMLSerializer.

(defpackage :clairn/script/traversal
  (:use :cl :clairn.util)
  (:import-from :clairn/script/host #:*window* #:wdata #:window #:window-document #:window-js)
  (:import-from :clairn/script/binding #:%this #:call-helper #:definterface #:dom-throw
                #:illegal-invocation #:instance-for #:js-list #:js-type-error #:nan-p #:nullish
                #:num #:target #:target-js #:unwrap #:unwrap-node #:watch-document #:wclass #:wrap)
  (:import-from :clairn/script/events #:define-event-handlers #:fire-event)
  (:import-from :clairn/script/node #:iterators-node-removed #:u32)
  (:import-from :clairn/script/element #:set-window-timer)
  (:import-from :clairn/script/html #:form-controls #:select-options)
  (:import-from :clairn/dom #:contains-p #:document #:document-content-type #:document-p
                #:document-url #:element #:element-p #:inner-html #:node #:node-first-child
                #:node-last-child #:node-next-sibling #:node-parent #:node-previous-sibling
                #:node-type #:outer-html)
  (:import-from :clairn/js #:call-function #:callable-p #:construct #:define-property
                #:host-class-constructor #:host-class-prototype #:invoke-method #:js-array-to-list
                #:js-number #:js-object-p #:js-string #:make-function #:make-host-object
                #:make-js-object #:property #:throw-js-value)
  (:import-from :clairn/html)
  (:export #:install-collection-protocols))
(in-package :clairn/script/traversal)

;;; ---- NodeFilter

(definterface "NodeFilter" ()
  (:const "FILTER_ACCEPT" 1) (:const "FILTER_REJECT" 2) (:const "FILTER_SKIP" 3)
  (:const "SHOW_ALL" (js-number 4294967295))
  (:const "SHOW_ELEMENT" 1) (:const "SHOW_ATTRIBUTE" 2) (:const "SHOW_TEXT" 4)
  (:const "SHOW_CDATA_SECTION" 8) (:const "SHOW_ENTITY_REFERENCE" 16) (:const "SHOW_ENTITY" 32)
  (:const "SHOW_PROCESSING_INSTRUCTION" 64) (:const "SHOW_COMMENT" 128)
  (:const "SHOW_DOCUMENT" 256) (:const "SHOW_DOCUMENT_TYPE" 512)
  (:const "SHOW_DOCUMENT_FRAGMENT" 1024) (:const "SHOW_NOTATION" 2048))

(defstruct traverser
  root
  (show 4294967295)          ; whatToShow, an unsigned 32-bit integer
  (filter nil)               ; the JavaScript filter (a function or an object), or NIL
  (current nil)              ; TreeWalker: the current node; NodeIterator: the reference node
  (before t)                 ; NodeIterator: the pointer is before the reference node
  (active nil)
  (iterator nil))

(defun filter-node (traverser node)
  "The result of filtering NODE: 1 accept, 2 reject, 3 skip (DOM Standard, \"filter\")."
  (when (traverser-active traverser)
    (dom-throw "InvalidStateError" "The filter is already running"))
  (cond ((not (logbitp (1- (node-type node)) (traverser-show traverser))) 3)
        ((null (traverser-filter traverser)) 1)
        (t
         (let ((filter (traverser-filter traverser)))
           (setf (traverser-active traverser) t)
           (unwind-protect
                (let ((result (if (callable-p filter)
                                  (call-function filter :undefined (wrap node))
                                  (let ((accept (property filter "acceptNode")))
                                    (unless (callable-p accept)
                                      (js-type-error "The filter has no acceptNode function"))
                                    (call-function accept filter (wrap node))))))
                  (ldb (byte 16 0) (u32 result)))
             (setf (traverser-active traverser) nil))))))

(defun make-traverser-for (root what-to-show filter iterator)
  (make-traverser :root root :current root :iterator iterator
                  :show (if (eq what-to-show :undefined) 4294967295 (u32 what-to-show))
                  :filter (cond ((nullish filter) nil)
                                ((js-object-p filter) filter)
                                (t (js-type-error "The filter is not an object")))))

(defmacro define-traverser-members (name)
  `(definterface ,name ()
     (:get "root" :node (tr) (traverser-root tr))
     (:get "whatToShow" :num (tr) (traverser-show tr))
     (:get "filter" :any (tr) (or (traverser-filter tr) :null))))

;;; ---- TreeWalker

(defun walker-child (tw first)
  (let* ((start (traverser-current tw))
         (root (traverser-root tw))
         (node (if first (node-first-child start) (node-last-child start))))
    (loop while node
          do (let ((r (filter-node tw node)))
               (when (= r 1) (return (setf (traverser-current tw) node)))
               (let ((child (and (= r 3)
                                 (if first (node-first-child node) (node-last-child node)))))
                 (if child
                     (setf node child)
                     (loop
                       (when (null node) (return))
                       (let ((sibling (if first
                                          (node-next-sibling node)
                                          (node-previous-sibling node))))
                         (when sibling (setf node sibling) (return))
                         (let ((parent (node-parent node)))
                           (when (or (null parent) (eq parent root) (eq parent start))
                             (return-from walker-child nil))
                           (setf node parent))))))))))

(defun walker-sibling (tw next)
  (let ((node (traverser-current tw))
        (root (traverser-root tw)))
    (when (eq node root) (return-from walker-sibling nil))
    (loop
      (let ((sibling (if next (node-next-sibling node) (node-previous-sibling node))))
        (loop while sibling
              do (setf node sibling)
                 (let ((r (filter-node tw node)))
                   (when (= r 1)
                     (return-from walker-sibling (setf (traverser-current tw) node)))
                   (setf sibling (if next (node-first-child node) (node-last-child node)))
                   (when (or (= r 2) (null sibling))
                     (setf sibling (if next
                                       (node-next-sibling node)
                                       (node-previous-sibling node))))))
        (setf node (node-parent node))
        (when (or (null node) (eq node root)) (return nil))
        (when (= (filter-node tw node) 1) (return nil))))))

(definterface "TreeWalker" (:type traverser)
  (:get "currentNode" :node (tw) (traverser-current tw))
  (:set "currentNode" (tw (node :node!)) (setf (traverser-current tw) node))
  (:method "parentNode" :node (tw)
    (let ((node (traverser-current tw)) (root (traverser-root tw)))
      (loop while (and node (not (eq node root)))
            do (setf node (node-parent node))
               (when (and node (= (filter-node tw node) 1))
                 (return (setf (traverser-current tw) node))))))
  (:method "firstChild" :node (tw) (walker-child tw t))
  (:method "lastChild" :node (tw) (walker-child tw nil))
  (:method "nextSibling" :node (tw) (walker-sibling tw t))
  (:method "previousSibling" :node (tw) (walker-sibling tw nil))
  (:method "previousNode" :node (tw)
    (block %previous
     (let ((node (traverser-current tw)) (root (traverser-root tw)))
      (loop while (not (eq node root))
            do (let ((sibling (node-previous-sibling node)))
                 (loop while sibling
                       do (setf node sibling)
                          (let ((r (filter-node tw node)))
                            (loop while (and (/= r 2) (node-last-child node))
                                  do (setf node (node-last-child node)
                                           r (filter-node tw node)))
                            (when (= r 1)
                              (return-from %previous (setf (traverser-current tw) node))))
                          (setf sibling (node-previous-sibling node)))
                 (when (or (eq node root) (null (node-parent node)))
                   (return-from %previous nil))
                 (setf node (node-parent node))
                 (when (= (filter-node tw node) 1)
                   (return-from %previous (setf (traverser-current tw) node)))))
      nil)))
  (:method "nextNode" :node (tw)
    (block %next
     (let ((node (traverser-current tw)) (root (traverser-root tw)) (r 1))
      (loop
        (loop while (and (/= r 2) (node-first-child node))
              do (setf node (node-first-child node)
                       r (filter-node tw node))
                 (when (= r 1)
                   (return-from %next (setf (traverser-current tw) node))))
        (let ((sibling nil) (temp node))
          (loop while temp
                do (when (eq temp root) (return-from %next nil))
                   (setf sibling (node-next-sibling temp))
                   (when sibling (setf node sibling) (return))
                   (setf temp (node-parent temp)))
          (when (null sibling) (return-from %next nil)))
        (setf r (filter-node tw node))
        (when (= r 1)
          (return-from %next (setf (traverser-current tw) node))))))))
(define-traverser-members "TreeWalker")

;;; ---- NodeIterator

(defun following-node (node root)
  (or (node-first-child node)
      (loop while (and node (not (eq node root)))
            do (when (node-next-sibling node) (return (node-next-sibling node)))
               (setf node (node-parent node)))))

(defun preceding-node (node root)
  (cond ((eq node root) nil)
        ((node-previous-sibling node)
         (let ((n (node-previous-sibling node)))
           (loop while (node-last-child n) do (setf n (node-last-child n)))
           n))
        (t (node-parent node))))

(defun iterator-traverse (it next)
  (let ((node (traverser-current it))
        (before (traverser-before it))
        (root (traverser-root it)))
    (loop
      (cond (next
             (if before
                 (setf before nil)
                 (progn (setf node (following-node node root))
                        (when (null node) (return-from iterator-traverse nil)))))
            (t
             (if before
                 (progn (setf node (preceding-node node root))
                        (when (null node) (return-from iterator-traverse nil)))
                 (setf before t))))
      (when (= (filter-node it node) 1) (return)))
    (setf (traverser-current it) node
          (traverser-before it) before)
    node))

(defun iterators-node-removed (child parent previous)
  "The NodeIterator pre-removing steps, done after CHILD left PARENT
(PREVIOUS: its former previous sibling)."
  (dolist (it (wdata :node-iterators))
    (let ((root (traverser-root it)))
      (unless (or (eq child root)
                  (not (contains-p child (traverser-current it)))
                  (not (contains-p root parent)))
        (block adjust
          (when (traverser-before it)
            (let ((next (if previous (node-next-sibling previous) (node-first-child parent)))
                  (p parent))
              (loop while (and (null next) p (not (eq p root)))
                    do (setf next (node-next-sibling p)
                             p (node-parent p)))
              (when next
                (setf (traverser-current it) next)
                (return-from adjust)))
            (setf (traverser-before it) nil))
          (setf (traverser-current it)
                (if previous
                    (let ((n previous))
                      (loop while (node-last-child n) do (setf n (node-last-child n)))
                      n)
                    parent)))))))

(definterface "NodeIterator" (:type traverser)
  (:get "referenceNode" :node (it) (traverser-current it))
  (:get "pointerBeforeReferenceNode" :bool (it) (traverser-before it))
  (:method "nextNode" :node (it) (iterator-traverse it t))
  (:method "previousNode" :node (it) (iterator-traverse it nil))
  (:method "detach" :void (it) nil))
(define-traverser-members "NodeIterator")

(definterface "Document" ()
  (:method "createTreeWalker" :any (d (root :node!) &optional what-to-show filter)
    (make-host-object (wclass "TreeWalker")
                      (make-traverser-for root what-to-show filter nil)))
  (:method "createNodeIterator" :any (d (root :node!) &optional what-to-show filter)
    (let ((it (make-traverser-for root what-to-show filter t))
          (window *window*))
      ;; the iterators follow the removals of nodes; the oldest are forgotten
      (push it (wdata :node-iterators window))
      (when (> (length (wdata :node-iterators window)) 4000)
        (setf (wdata :node-iterators window) (subseq (wdata :node-iterators window) 0 2000)))
      (make-host-object (wclass "NodeIterator") it))))

;;; ---- AbortController, AbortSignal

(defstruct (abort-signal (:include target))
  (aborted nil)
  (reason :undefined)
  (dependents '()))          ; the signals of AbortSignal.any that follow this one

(defun make-signal-object ()
  (let ((signal (make-abort-signal)))
    (setf (target-js signal) (make-host-object (wclass "AbortSignal") signal))
    signal))

(defun abort-reason (reason name message &optional (window *window*))
  (if (eq reason :undefined)
      (construct (property (window-js window) "DOMException")
                 (js-string message) (js-string name))
      reason))

(defun constructor-window (constructor interface)
  "The window (the current one or one of its frames) whose INTERFACE object is CONSTRUCTOR."
  (or (find-if (lambda (w) (eq constructor (host-class-constructor (wclass interface w))))
               (wdata :frames))
      *window*))

(defun signal-abort (signal reason)
  "Abort SIGNAL with REASON (a JavaScript value); the abort event."
  (unless (abort-signal-aborted signal)
    (let ((all (list signal)))
      ;; first every dependent is marked, then the events are fired
      (setf (abort-signal-aborted signal) t
            (abort-signal-reason signal) reason)
      (let ((queue (copy-list (abort-signal-dependents signal))))
        (loop while queue
              do (let ((d (pop queue)))
                   (unless (abort-signal-aborted d)
                     (setf (abort-signal-aborted d) t
                           (abort-signal-reason d) reason)
                     (setf all (nconc all (list d)))
                     (setf queue (append queue (abort-signal-dependents d)))))))
      (dolist (s all)
        (fire-event s "abort")))))

(definterface "AbortSignal" (:parent "EventTarget" :type abort-signal)
  (:get "aborted" :bool (s) (abort-signal-aborted s))
  (:get "reason" :any (s) (abort-signal-reason s))
  (:method "throwIfAborted" :void (s)
    (when (abort-signal-aborted s) (throw-js-value (abort-signal-reason s))))
  (:static "abort" :any (&optional reason)
    (let ((signal (make-signal-object)))
      (setf (abort-signal-aborted signal) t
            (abort-signal-reason signal)
            (abort-reason reason "AbortError" "signal is aborted without reason"
                          (constructor-window %this "AbortSignal")))
      (target-js signal)))
  (:static "timeout" :any (ms)
    (let ((signal (make-signal-object))
          (window *window*)
          (delay (let ((n (num ms))) (if (or (nan-p n) (< n 0)) 0 n))))
      (set-window-timer (lambda ()
                          (signal-abort signal
                                        (abort-reason :undefined "TimeoutError"
                                                      "signal timed out")))
                        delay nil window)
      (target-js signal)))
  (:static "any" :any (signals)
    (let ((signal (make-signal-object))
          (sources (mapcar (lambda (v)
                             (let ((s (unwrap v)))
                               (if (abort-signal-p s)
                                   s
                                   (js-type-error "AbortSignal.any: not an AbortSignal"))))
                           (js-array-to-list (call-helper "toArray" signals)))))
      (let ((aborted (find-if #'abort-signal-aborted sources)))
        (if aborted
            (setf (abort-signal-aborted signal) t
                  (abort-signal-reason signal) (abort-signal-reason aborted))
            (dolist (s sources)
              (setf (abort-signal-dependents s)
                    (append (abort-signal-dependents s) (list signal))))))
      (target-js signal))))
(define-event-handlers "AbortSignal" '("abort"))

(definterface "AbortController"
    (:type abort-signal
     :constructor (lambda (new-target args)
                    (declare (ignore args))
                    (instance-for new-target "AbortController" (make-signal-object))))
  (:get "signal" :any (s) (target-js s))
  (:method "abort" :void (s &optional reason)
    (signal-abort s (abort-reason reason "AbortError" "signal is aborted without reason"))))

;;; ---- DOMParser, XMLSerializer

(defun parse-document-from-string (markup type)
  (let* ((window *window*)
         (url (document-url (window-document window)))
         (document (if (string= type "text/html")
                       (clairn.html:parse-html markup :url url :shadow-roots nil)
                       ;; an XML document: the report of its error in it (Chrome)
                       (multiple-value-bind (document errors)
                           (clairn.html:parse-xml markup :url url :content-type type)
                         (when errors (clairn.html:insert-xml-error-report document errors))
                         document))))
    (setf (document-content-type document) type)
    (watch-document window document)
    document))

(definterface "DOMParser" (:constructor (lambda (new-target args)
                                          (declare (ignore args))
                                          (instance-for new-target "DOMParser" :dom-parser)))
  (:method "parseFromString" :node (p (markup :str) (type :str))
    (unless (member type '("text/html" "text/xml" "application/xml" "application/xhtml+xml"
                           "image/svg+xml")
                    :test #'string=)
      (js-type-error "The type '~A' is not supported" type))
    (parse-document-from-string markup type)))

(definterface "XMLSerializer" (:constructor (lambda (new-target args)
                                              (declare (ignore args))
                                              (instance-for new-target "XMLSerializer"
                                                            :xml-serializer)))
  (:method "serializeToString" :str (s (node :node!))
    (if (document-p node) (inner-html node) (outer-html node))))

;;; ---- iteration over the collections; Symbol.unscopables

(defun install-collection-protocols (window)
  "Give the collections their iterators (those of Array, which work on any
indexed object) and the mixin methods their Symbol.unscopables."
  (let* ((global (window-js window))
         (symbol (property global "Symbol"))
         (iterator (property symbol "iterator"))
         (unscopables (property symbol "unscopables"))
         (array-proto (property (property global "Array") "prototype")))
    (flet ((proto (name) (host-class-prototype (wclass name window))))
      (loop for (name with-for-each) in '(("NodeList" t) ("DOMTokenList" t) ("HTMLCollection" nil)
                                          ("NamedNodeMap" nil) ("CSSRuleList" nil)
                                          ("CSSStyleDeclaration" nil))
            do (define-property (proto name) iterator (property array-proto iterator))
               (when with-for-each
                 (dolist (method '("forEach" "keys" "values" "entries"))
                   (define-property (proto name) method (property array-proto method)
                     :enumerable t))))
      (flet ((list-iterator (name items)
               (define-property
                   (proto name) iterator
                 (make-function "[Symbol.iterator]" 0
                                (lambda (this args)
                                  (declare (ignore args))
                                  (let ((element (unwrap-node this)))
                                    (unless (element-p element) (illegal-invocation))
                                    (invoke-method (js-list (mapcar #'wrap (funcall items element)))
                                                   "values")))))))
        (list-iterator "HTMLFormElement" #'form-controls)
        (list-iterator "HTMLSelectElement" #'select-options))
      ;; the methods that `with (element)` does not see
      (loop for (name . methods) in
            '(("Element" "before" "after" "replaceWith" "remove" "prepend" "append"
               "replaceChildren" "slot")
              ("CharacterData" "before" "after" "replaceWith" "remove")
              ("DocumentType" "before" "after" "replaceWith" "remove")
              ("Document" "prepend" "append" "replaceChildren" "fullscreen")
              ("DocumentFragment" "prepend" "append" "replaceChildren"))
            do (let ((o (make-js-object :null)))
                 (dolist (method methods) (setf (property o method) t))
                 (define-property (proto name) unscopables o :writable nil))))))
