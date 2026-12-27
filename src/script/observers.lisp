;;;; MutationObserver and custom elements.

(defpackage :clairn/script/observers
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*window* #:wdata #:window #:window-document #:window-js)
  (:import-from :clairn/script/binding #:arg #:call-helper #:call-reporting #:definterface
                #:dict-bool #:dict-get #:dom-throw #:instance-for #:js-entry #:js-list #:js-object
                #:js-type-error #:jstr #:new-promise #:nullish #:resolved-promise #:str #:target
                #:target-js #:wclass #:wrap)
  (:import-from :clairn/script/node #:*mutation-batch* #:call-with-mutation-batch
                #:custom-element-attribute-changed #:custom-element-connected
                #:custom-element-disconnected #:custom-element-moved #:element-created
                #:in-main-document-p #:invalidate #:namespace-uri #:observe-attribute #:observe-insert
                #:observe-remove #:observe-text #:static-node-list)
  (:import-from :clairn/script/html #:construct-custom-element)
  (:import-from :clairn/script/window #:custom-element-registry)
  (:import-from :clairn/dom #:attr #:attr-local-name #:attr-name #:attr-namespace #:attr-value
                #:character-data #:document #:element #:element-attributes #:element-local-name
                #:element-namespace #:element-p #:find-elements #:get-attribute #:make-element
                #:node #:node-next-sibling #:node-parent #:node-plist #:node-previous-sibling)
  (:import-from :clairn/js #:call-function #:callable-p #:construct #:js-array-to-list
                #:js-object-p #:js-string #:make-function #:make-host-object #:object-prototype
                #:property #:value-to-boolean))
(in-package :clairn/script/observers)

;;; ---- MutationObserver

(defstruct (mobserver (:include target))
  callback
  (records '())              ; newest first; plists
  (registrations '()))

(defstruct registration
  observer node child-list attributes character-data subtree
  attribute-old-value character-data-old-value attribute-filter)

(defun node-registrations (node) (getf (node-plist node) :mo-registrations))

(defun interested-registrations (target predicate)
  "The registrations that see a mutation at TARGET for which PREDICATE holds."
  (let ((result '()))
    (do ((node target (node-parent node)))
        ((null node))
      (let ((plist (node-plist node)))
        (when plist
          (dolist (r (getf plist :mo-registrations))
            (when (and (or (eq node target) (registration-subtree r))
                       (funcall predicate r)
                       (not (find (registration-observer r) result :key #'registration-observer)))
              (push r result))))))
    result))

(defun queue-record (observer record)
  (push record (mobserver-records observer))
  (let ((window *window*))
    (unless (wdata :mo-scheduled window)
      (setf (wdata :mo-scheduled window) t)
      (call-function (property (window-js window) "queueMicrotask") :undefined
                     (make-function "" 0
                                    (lambda (this args)
                                      (declare (ignore this args))
                                      (deliver-mutation-records window)
                                      :undefined))))))

(defun record-object (record)
  (flet ((nodes (list) (static-node-list list)))
    (js-object "type" (js-string (getf record :type))
               "target" (wrap (getf record :target))
               "addedNodes" (nodes (getf record :added))
               "removedNodes" (nodes (getf record :removed))
               "previousSibling" (wrap (getf record :previous))
               "nextSibling" (wrap (getf record :next))
               "attributeName" (jstr (getf record :attribute))
               "attributeNamespace" (jstr (getf record :namespace))
               "oldValue" (jstr (getf record :old)))))

(defun take-records (observer)
  (let ((records (nreverse (mobserver-records observer))))
    (setf (mobserver-records observer) '())
    (js-list (mapcar #'record-object records))))

(defun add-transient-registrations (parent child)
  "CHILD leaves PARENT: the observers of the subtrees it was in go on
seeing what happens inside it until their records are delivered."
  (do ((node parent (node-parent node)))
      ((null node))
    (let ((plist (node-plist node)))
      (when plist
        (dolist (r (getf plist :mo-registrations))
          (when (and (registration-subtree r)
                     (not (find (registration-observer r) (node-registrations child)
                                :key #'registration-observer)))
            (let ((transient (copy-registration r)))
              (setf (registration-node transient) child)
              (push transient (getf (node-plist child) :mo-registrations))
              (push transient (wdata :transient-registrations)))))))))

(defun remove-transient-registrations (window)
  (dolist (r (wdata :transient-registrations window))
    (let ((node (registration-node r)))
      (setf (getf (node-plist node) :mo-registrations)
            (remove r (getf (node-plist node) :mo-registrations)))))
  (setf (wdata :transient-registrations window) '()))

(defun deliver-mutation-records (window)
  (setf (wdata :mo-scheduled window) nil)
  (when (wdata :transient-registrations window)
    (remove-transient-registrations window))
  (dolist (observer (reverse (wdata :observers window)))
    (when (mobserver-records observer)
      (let ((records (take-records observer)))
        (call-reporting (mobserver-callback observer) (target-js observer)
                        records (target-js observer))))))

(defun batch-entry (parent)
  "The entry of PARENT in the current batch: (parent removed added previous next)."
  (or (assoc parent (car *mutation-batch*))
      (let ((entry (list parent '() '() nil nil)))
        (push entry (car *mutation-batch*))
        entry)))

(defun call-with-mutation-batch (primary function)
  (if (or *mutation-batch* (null (wdata :observers)))
      (funcall function)
      (let ((*mutation-batch* (list '())))
        (multiple-value-prog1 (funcall function)
          (let* ((entries (reverse (car *mutation-batch*)))
                 (own (assoc primary entries)))
            (when own (setf entries (append (remove own entries) (list own))))
            (setf *mutation-batch* nil)
            (dolist (entry entries)
              (destructuring-bind (parent removed added previous next) entry
                (let ((removed (reverse removed)) (added (reverse added)))
                  (dolist (r (interested-registrations parent #'registration-child-list))
                    (queue-record
                     (registration-observer r)
                     (list :type "childList" :target parent :added added :removed removed
                           :previous (if added (node-previous-sibling (first added)) previous)
                           :next (if added (node-next-sibling (lastcar added)) next))))))))))))

(defun observe-insert (parent child)
  (when *mutation-batch*
    (push child (third (batch-entry parent)))
    (return-from observe-insert nil))
  (dolist (r (interested-registrations parent #'registration-child-list))
    (queue-record (registration-observer r)
                  (list :type "childList" :target parent :added (list child)
                        :previous (node-previous-sibling child)
                        :next (node-next-sibling child)))))

(defun observe-remove (parent child previous next)
  (add-transient-registrations parent child)
  (when *mutation-batch*
    (let ((entry (batch-entry parent)))
      (unless (second entry) (setf (fourth entry) previous))
      (setf (fifth entry) next)
      (push child (second entry)))
    (return-from observe-remove nil))
  (dolist (r (interested-registrations parent #'registration-child-list))
    (queue-record (registration-observer r)
                  (list :type "childList" :target parent :removed (list child)
                        :previous previous :next next))))

(defun observe-attribute (element name old)
  (dolist (r (interested-registrations
              element
              (lambda (r)
                (and (registration-attributes r)
                     (or (null (registration-attribute-filter r))
                         (member name (registration-attribute-filter r) :test #'string=))))))
    (let ((attr (find-if (lambda (a) (and (attr-namespace a) (string= (attr-name a) name)))
                         (element-attributes element))))
      (queue-record (registration-observer r)
                    (list :type "attributes" :target element
                          :attribute (if attr (or (attr-local-name attr) name) name)
                          :namespace (and attr (namespace-uri (attr-namespace attr)))
                          :old (and (registration-attribute-old-value r) old))))))

(defun observe-text (node old)
  (dolist (r (interested-registrations node #'registration-character-data))
    (queue-record (registration-observer r)
                  (list :type "characterData" :target node
                        :old (and (registration-character-data-old-value r) old)))))

(defun observer-disconnect (observer)
  (dolist (r (mobserver-registrations observer))
    (let ((node (registration-node r)))
      (setf (getf (node-plist node) :mo-registrations)
            (remove r (getf (node-plist node) :mo-registrations)))))
  (setf (mobserver-registrations observer) '()
        (mobserver-records observer) '()))

(definterface "MutationObserver"
    (:type mobserver
     :constructor (lambda (new-target args)
                    (let ((callback (arg args 0)))
                      (unless (callable-p callback)
                        (js-type-error "MutationObserver: the callback is not a function"))
                      (let ((o (make-mobserver :callback callback)))
                        (setf (target-js o) (instance-for new-target "MutationObserver" o))))))
  (:method "observe" :void (o (node :node!) &optional options)
    (let* ((attribute-old (dict-get options "attributeOldValue"))
           (filter (dict-get options "attributeFilter"))
           (cd-old (dict-get options "characterDataOldValue"))
           (attributes (let ((v (dict-get options "attributes")))
                         (if (eq v :undefined)
                             (or (not (eq attribute-old :undefined)) (not (eq filter :undefined)))
                             (value-to-boolean v))))
           (character-data (let ((v (dict-get options "characterData")))
                             (if (eq v :undefined)
                                 (not (eq cd-old :undefined))
                                 (value-to-boolean v))))
           (child-list (dict-bool options "childList")))
      (unless (or child-list attributes character-data)
        (js-type-error "MutationObserver.observe: nothing to observe"))
      (when (or (and (not attributes)
                     (or (and (not (eq attribute-old :undefined)) (value-to-boolean attribute-old))
                         (not (eq filter :undefined))))
                (and (not character-data)
                     (not (eq cd-old :undefined)) (value-to-boolean cd-old)))
        (js-type-error "MutationObserver.observe: the options contradict each other"))
      (let ((old (find o (node-registrations node) :key #'registration-observer)))
        (when old
          (setf (getf (node-plist node) :mo-registrations)
                (remove old (node-registrations node)))
          (setf (mobserver-registrations o) (remove old (mobserver-registrations o)))))
      (let ((r (make-registration
                :observer o :node node :child-list child-list :attributes attributes
                :character-data character-data :subtree (dict-bool options "subtree")
                :attribute-old-value (and (not (eq attribute-old :undefined))
                                          (value-to-boolean attribute-old))
                :character-data-old-value (and (not (eq cd-old :undefined))
                                               (value-to-boolean cd-old))
                :attribute-filter (and (js-object-p filter)
                                       (mapcar #'str (js-array-to-list filter))))))
        (push r (getf (node-plist node) :mo-registrations))
        (push r (mobserver-registrations o))
        (pushnew o (wdata :observers)))))
  (:method "disconnect" :void (o) (observer-disconnect o))
  (:method "takeRecords" :any (o) (take-records o)))

;;; ---- custom elements

(defstruct definition
  name constructor prototype observed connected disconnected adopted attribute-changed
  extends connected-move)

(defun custom-element-moved (element)
  "ELEMENT was moved with moveBefore: connectedMoveCallback, or else the
callbacks of a removal and an insertion."
  (let ((definition (getf (node-plist element) :custom-definition)))
    (when definition
      (cond ((definition-connected-move definition)
             (call-lifecycle (definition-connected-move definition) element))
            (t
             (call-lifecycle (definition-disconnected definition) element)
             (call-lifecycle (definition-connected definition) element))))))

(defun custom-element-table ()
  (or (wdata :custom-elements)
      (setf (wdata :custom-elements) (make-hash-table :test 'equal))))

(defun find-definition (element)
  (let ((table (wdata :custom-elements)))
    (and table
         (eq (element-namespace element) :html)
         (let ((name (element-local-name element)))
           (if (find #\- name)
               (gethash name table)
               (let ((is (or (getf (node-plist element) :is) (get-attribute element "is"))))
                 (and is
                      (let ((d (gethash is table)))
                        (and d (equal (definition-extends d) name) d)))))))))

(defun valid-custom-element-name-p (name)
  (and (plusp (length name))
       (ascii-lower-p (char name 0))
       (find #\- name)
       (notany #'ascii-upper-p name)
       (not (member name '("annotation-xml" "color-profile" "font-face" "font-face-src"
                           "font-face-uri" "font-face-format" "font-face-name" "missing-glyph")
                    :test #'string=))))

(defun call-lifecycle (function element &rest args)
  (when (callable-p function)
    (apply #'call-reporting function (wrap element) args)))

(defun upgrade-element (element definition)
  (unless (getf (node-plist element) :custom-definition)
    (let ((window *window*))
      (setf (getf (node-plist element) :custom-definition) definition
            (getf (node-plist element) :custom) t
            (getf (node-plist element) :custom-prototype) (definition-prototype definition))
      (push element (wdata :upgrade-stack window))
      (unwind-protect
           (js-entry (construct (definition-constructor definition)))
        (pop (wdata :upgrade-stack window)))
      ;; the prototype, also when the constructor did not reach HTMLElement
      (let ((wrapper (wrap element)))
        (unless (eq (object-prototype wrapper) (definition-prototype definition))
          (setf (object-prototype wrapper) (definition-prototype definition))))
      (when (in-main-document-p element) (invalidate :state element :defined)) ; :defined
      (when (definition-attribute-changed definition)
        (dolist (a (copy-list (element-attributes element)))
          (when (member (attr-name a) (definition-observed definition) :test #'string=)
            (call-lifecycle (definition-attribute-changed definition) element
                            (js-string (attr-name a)) :null (js-string (attr-value a)) :null))))
      (when (in-main-document-p element)
        (call-lifecycle (definition-connected definition) element)))))

(defun construct-custom-element (new-target)
  "The HTMLElement constructor: called by the constructor of a custom element."
  (let* ((window *window*)
         (stack (wdata :upgrade-stack window)))
    (cond
      ((and stack (element-p (first stack)))
       (let* ((element (first stack))
              (wrapper (wrap element))
              (proto (property new-target "prototype")))
         (setf (first (wdata :upgrade-stack window)) :constructed)
         (when (js-object-p proto) (setf (object-prototype wrapper) proto))
         wrapper))
      (t
       (let ((definition (and (wdata :custom-elements window)
                              (loop for d being the hash-values of (wdata :custom-elements window)
                                    do (when (eq (definition-constructor d) new-target)
                                         (return d))))))
         (unless definition (js-type-error "Illegal constructor"))
         (let ((element (make-element (window-document window)
                                      (or (definition-extends definition)
                                          (definition-name definition)))))
           (setf (getf (node-plist element) :custom-definition) definition
                 (getf (node-plist element) :custom) t
                 (getf (node-plist element) :custom-prototype)
                 (let ((proto (property new-target "prototype")))
                   (if (js-object-p proto) proto (definition-prototype definition))))
           (when (definition-extends definition)
             (setf (getf (node-plist element) :is) (definition-name definition)))
           (wrap element)))))))

(defun element-created (element)
  "ELEMENT was made by a script: a defined custom element is upgraded at once."
  (when (wdata :custom-elements)
    (let ((definition (find-definition element)))
      (when definition (upgrade-element element definition)))))

(defun custom-element-connected (element)
  (let ((definition (getf (node-plist element) :custom-definition)))
    (if definition
        (call-lifecycle (definition-connected definition) element)
        (let ((definition (find-definition element)))
          (when definition (upgrade-element element definition))))))

(defun custom-element-disconnected (element)
  (let ((definition (getf (node-plist element) :custom-definition)))
    (when definition
      (call-lifecycle (definition-disconnected definition) element))))

(defun custom-element-attribute-changed (element name old new)
  (let ((definition (getf (node-plist element) :custom-definition)))
    (when (and definition (definition-attribute-changed definition)
               (member name (definition-observed definition) :test #'string=))
      (call-lifecycle (definition-attribute-changed definition) element
                      (js-string name) (jstr old) (jstr new) :null))))

(defun define-custom-element (name constructor options)
  (let ((table (custom-element-table)))
    (unless (callable-p constructor)
      (js-type-error "customElements.define: the constructor is not a function"))
    (unless (valid-custom-element-name-p name)
      (dom-throw "SyntaxError" "'~A' is not a valid custom element name" name))
    (when (gethash name table)
      (dom-throw "NotSupportedError" "The name '~A' has already been used" name))
    (loop for d being the hash-values of table
          do (when (eq (definition-constructor d) constructor)
               (dom-throw "NotSupportedError" "The constructor has already been used")))
    (let ((proto (property constructor "prototype"))
          (extends (let ((v (dict-get options "extends"))) (and (not (nullish v)) (str v)))))
      (unless (js-object-p proto)
        (js-type-error "customElements.define: the prototype is not an object"))
      (flet ((callback (name)
               (let ((f (property proto name))) (and (callable-p f) f))))
        (let* ((changed (callback "attributeChangedCallback"))
               (observed (and changed
                              (let ((v (property constructor "observedAttributes")))
                                (and (js-object-p v)
                                     (mapcar #'str (js-array-to-list
                                                    (call-helper "toArray" v)))))))
               (definition (make-definition
                            :name name :constructor constructor :prototype proto
                            :observed observed :connected (callback "connectedCallback")
                            :disconnected (callback "disconnectedCallback")
                            :adopted (callback "adoptedCallback")
                            :connected-move (callback "connectedMoveCallback")
                            :attribute-changed changed :extends extends)))
          (setf (gethash name table) definition)
          ;; upgrade the elements that are in the document
          (let ((document (window-document *window*)))
            (dolist (e (find-elements document
                                      (lambda (e) (eq (find-definition e) definition))))
              (upgrade-element e definition)))
          (let ((waiting (assoc name (wdata :when-defined) :test #'string=)))
            (when waiting
              (setf (wdata :when-defined) (remove waiting (wdata :when-defined)))
              (call-function (third waiting) :undefined constructor))))))))

(definterface "CustomElementRegistry" (:type window)
  (:method "define" :void (w (name :str) constructor &optional options)
    (define-custom-element name constructor options))
  (:method "get" :any (w (name :str))
    (let ((d (and (wdata :custom-elements w) (gethash name (wdata :custom-elements w)))))
      (if d (definition-constructor d) :undefined)))
  (:method "getName" :any (w constructor)
    (or (and (wdata :custom-elements w)
             (loop for d being the hash-values of (wdata :custom-elements w)
                   do (when (eq (definition-constructor d) constructor)
                        (return (js-string (definition-name d))))))
        :null))
  (:method "whenDefined" :any (w (name :str))
    (let ((d (and (wdata :custom-elements w) (gethash name (wdata :custom-elements w)))))
      (cond (d (resolved-promise (definition-constructor d)))
            ((not (valid-custom-element-name-p name))
             (call-helper "rejectedPromise" (js-string "SyntaxError")))
            (t
             (let ((waiting (assoc name (wdata :when-defined w) :test #'string=)))
               (if waiting
                   (second waiting)
                   (multiple-value-bind (promise resolve) (new-promise)
                     (push (list name promise resolve) (wdata :when-defined w))
                     promise)))))))
  (:method "upgrade" :void (w (root :node!))
    (when (wdata :custom-elements w)
      (flet ((visit (n)
               (when (element-p n)
                 (let ((d (find-definition n)))
                   (when d (upgrade-element n d))))))
        (visit root)
        (dolist (e (find-elements root (constantly t))) (visit e))))))

(defun custom-element-registry ()
  (or (wdata :registry)
      (setf (wdata :registry) (make-host-object (wclass "CustomElementRegistry") *window*))))
