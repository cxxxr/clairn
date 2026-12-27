;;;; The DOM tree.
;;;;
;;;; Nodes are structures; the children of a node are a doubly linked list
;;;; (first-child / next-sibling), so insertion and removal take constant time.
;;;; Names of elements and attributes are interned strings: two equal names
;;;; are EQ (see INTERN-NAME), which makes matching cheap.

(defpackage :clairn/dom
  (:use :cl :clairn/util)
  (:export
   ;; nodes
   #:node #:node-p #:node-parent #:node-first-child #:node-last-child
   #:node-previous-sibling #:node-next-sibling #:node-document #:node-type
   #:node-js #:node-plist
   #:document #:document-p #:make-document #:document-url #:document-mode
   #:document-encoding #:document-content-type #:document-element
   #:document-body #:document-head #:document-title #:document-doctype
   #:document-mutation-hook #:document-id-table #:document-base-element
   #:doctype #:doctype-p #:make-doctype #:doctype-name #:doctype-public-id
   #:doctype-system-id
   #:element #:element-p #:make-element #:element-local-name #:element-namespace
   #:element-prefix #:element-attributes #:element-tag-name #:element-style
   #:element-box #:element-template-content #:element-flags
   #:element-id #:element-classes #:element-state
   #:text #:text-p #:make-text #:text-data
   #:comment #:comment-p #:make-comment #:comment-data
   #:cdata-section-p
   #:processing-instruction #:processing-instruction-p #:make-processing-instruction
   #:processing-instruction-target #:processing-instruction-data
   #:document-fragment #:document-fragment-p #:make-document-fragment
   #:document-fragment-host
   #:character-data-p #:character-data
   ;; names
   #:intern-name #:name-member #:html-element-p #:element-named-p
   ;; attributes
   #:attr #:make-attr #:attr-name #:attr-value #:attr-namespace #:attr-prefix
   #:attr-local-name
   #:get-attribute #:set-attribute #:remove-attribute #:has-attribute
   #:find-attr #:attribute-or #:element-class-list #:copy-attr
   ;; tree
   #:append-child #:insert-before #:remove-child #:replace-child #:remove-node
   #:remove-all-children #:adopt-node #:clone-node
   #:do-children #:do-descendants #:do-ancestors #:children #:child-elements
   #:child-count #:next-in-tree #:next-skipping-children #:contains-p
   #:first-element-child #:next-element-sibling #:previous-element-sibling
   #:last-element-child #:node-root #:node-index #:connected-p #:shadow-root-host
   #:text-content #:set-text-content
   #:get-element-by-id #:get-elements-by-tag-name #:get-elements-by-class-name
   #:find-element #:find-elements #:parent-element
   ;; the top layer and inertness
   #:top-layer #:blocking-modal #:inert-p
   ;; serialization
   #:inner-html #:outer-html #:serialize-node #:dump-tree
   #:escape-html-text #:void-element-name-p))

(in-package :clairn/dom)

;;; ---- interned names

(defvar *names* (make-hash-table :test 'equal :size 512))

(defun intern-name (string)
  "The canonical string equal to STRING: interned names are EQ when equal."
  (declare (string string))
  (or (gethash string *names*)
      (let ((s (coerce string 'simple-string)))
        (setf (gethash s *names*) s))))

;;; ---- node structures

(defstruct (node (:constructor nil) (:copier nil) (:predicate node-p))
  (parent nil)
  (first-child nil)
  (last-child nil)
  (previous-sibling nil)
  (next-sibling nil)
  (document nil)             ; the node document (NIL for a document itself)
  (js nil)                   ; the JavaScript wrapper object, once made
  (plist nil))               ; a plist for other modules

(defstruct (document (:include node) (:constructor %make-document) (:copier nil))
  (url nil)
  (mode :no-quirks)          ; :no-quirks, :limited-quirks or :quirks
  (encoding "UTF-8")
  (content-type "text/html")
  (id-table nil)             ; id -> elements, made on demand
  (mutation-hook nil)        ; function (kind node &rest details), or NIL
  (title-cache nil)
  (base-cache :unknown))     ; the first base element with href, or NIL

(defstruct (doctype (:include node) (:constructor %make-doctype) (:copier nil))
  (name "" :type string)
  (public-id "" :type string)
  (system-id "" :type string))

(defstruct (attr (:constructor %make-attr (name value &optional namespace prefix local-name)))
  (name "" :type simple-string)       ; the qualified name (interned)
  (value "" :type string)
  (namespace nil)                     ; NIL, :xlink, :xml or :xmlns
  (prefix nil)
  (local-name nil))

(declaim (inline make-attr))
(defun make-attr (name value &optional namespace prefix local-name)
  (%make-attr (intern-name name) value namespace prefix
              (if local-name (intern-name local-name) nil)))

(defstruct (element (:include node) (:constructor %make-element) (:copier nil))
  (local-name "" :type simple-string) ; interned
  (namespace :html)                   ; :html, :svg or :mathml
  (prefix nil)
  (attributes '())                    ; list of ATTR, in source order
  (id nil)                            ; cached value of the id attribute
  (classes :unknown)                  ; cached list of class names (interned)
  (style nil)                         ; computed style (clairn.style)
  (box nil)                           ; layout box (clairn/layout)
  (template-content nil)              ; the fragment of a <template>
  (state 0 :type fixnum)              ; bits: hover, focus, ... (clairn.style)
  (flags 0 :type fixnum))             ; bits for the parser and scripts

(defstruct (character-data (:include node) (:constructor nil) (:copier nil))
  (data "" :type string))

(defstruct (text (:include character-data) (:constructor %make-text) (:copier nil))
  (cdata nil))

(defstruct (comment (:include character-data) (:constructor %make-comment) (:copier nil)))

(defstruct (processing-instruction (:include character-data)
                                   (:constructor %make-processing-instruction)
                                   (:copier nil))
  (target "" :type string))

(defstruct (document-fragment (:include node) (:constructor %make-document-fragment)
                              (:copier nil))
  (host nil))

(defun cdata-section-p (node) (and (text-p node) (text-cdata node)))

(defun node-type (node)
  "The nodeType number of the DOM Standard."
  (etypecase node
    (element 1) (text (if (text-cdata node) 4 3))
    (processing-instruction 7) (comment 8)
    (document 9) (doctype 10) (document-fragment 11)))

(defmethod print-object ((node node) stream)
  (print-unreadable-object (node stream :type t)
    (typecase node
      (element (write-string (element-local-name node) stream)
       (when (element-id node) (format stream "#~A" (element-id node))))
      (character-data
       (let ((data (character-data-data node)))
         (prin1 (if (> (length data) 24) (subseq data 0 24) data) stream)))
      (t nil))))

;;; ---- constructors

(defun make-document (&key url (mode :no-quirks) (encoding "UTF-8")
                        (content-type "text/html"))
  (%make-document :url url :mode mode :encoding encoding :content-type content-type))

(defun make-doctype (document name &optional (public-id "") (system-id ""))
  (%make-doctype :document document :name name :public-id public-id :system-id system-id))

(defun make-element (document local-name &key (namespace :html) prefix attributes)
  "A new element.  ATTRIBUTES is a list of ATTR structures (not copied)."
  (let ((element (%make-element :document document
                                :local-name (intern-name local-name)
                                :namespace namespace :prefix prefix
                                :attributes attributes)))
    (when attributes
      (dolist (a attributes)
        (when (and (eq (attr-name a) (load-time-value (intern-name "id")))
                   (null (attr-namespace a)))
          (setf (element-id element) (attr-value a)))))
    (when (and (eq namespace :html)
               (eq (element-local-name element) (load-time-value (intern-name "template"))))
      (setf (element-template-content element)
            (%make-document-fragment :document document :host element)))
    element))

(defun make-text (document data)
  (%make-text :document document :data data))

(defun make-comment (document data)
  (%make-comment :document document :data data))

(defun make-processing-instruction (document target data)
  (%make-processing-instruction :document document :target target :data data))

(defun make-document-fragment (document)
  (%make-document-fragment :document document))

;;; ---- names

(declaim (inline html-element-p element-named-p))

(defun html-element-p (node)
  (and (element-p node) (eq (element-namespace node) :html)))

(defun name-member (name names)
  "The tail of NAMES (strings) that starts with a string equal to NAME, as
MEMBER with STRING= (the lengths are compared first)."
  (declare (string name))
  (let ((n (length name)))
    (loop for tail on names
          do (let ((s (car tail)))
               (declare (string s))
               (when (and (= (length s) n)
                          (or (eq s name)
                              (dotimes (i n t)
                                (unless (char= (char s i) (char name i)) (return nil)))))
                 (return tail))))))

(defun element-named-p (node name)
  "True when NODE is an HTML element whose local name is NAME (interned)."
  (and (element-p node)
       (eq (element-local-name node) name)
       (eq (element-namespace node) :html)))

(defun element-tag-name (element)
  "The qualified name, uppercased for HTML elements in HTML documents."
  (let ((name (if (element-prefix element)
                  (concat (element-prefix element) ":" (element-local-name element))
                  (element-local-name element))))
    (if (eq (element-namespace element) :html)
        (ascii-upcase name)
        name)))

;;; ---- mutation notification

(declaim (inline owner-document))
(defun owner-document (node)
  (if (document-p node) node (node-document node)))

(defmacro notify (node kind &rest details)
  "Call the mutation hook of NODE's document, if it has one."
  (let ((doc (gensym)) (hook (gensym)))
    `(let* ((,doc (owner-document ,node))
            (,hook (and ,doc (document-mutation-hook ,doc))))
       (when ,hook (funcall ,hook ,kind ,node ,@details)))))

(defun notify-before-removal (parent node)
  "NODE is about to leave its parent PARENT (NIL: all the children of PARENT
are): the scripts may run first (the focus leaves it), and may change the tree."
  (notify parent :before-remove node))

;;; ---- attributes

(defun find-attr (element name &optional namespace)
  "The ATTR of ELEMENT named NAME (a string), or NIL."
  (let ((name (intern-name name)))
    (dolist (a (element-attributes element))
      (when (and (eq (attr-name a) name)
                 (or (null namespace) (eq (attr-namespace a) namespace)))
        (return a)))))

(defun get-attribute (element name)
  "The value of the attribute NAME of ELEMENT, or NIL."
  (let ((attributes (element-attributes element)))
    (when attributes
      ;; (NAME is often the interned name itself: no hashing then)
      (dolist (a attributes)
        (when (eq (attr-name a) name)
          (return-from get-attribute (attr-value a))))
      (let ((name (gethash name *names*)))
        (when name
          (dolist (a attributes)
            (when (eq (attr-name a) name)
              (return (attr-value a)))))))))

(defun attribute-or (element name default)
  (or (get-attribute element name) default))

(defun has-attribute (element name)
  (and (get-attribute element name) t))

(defun attribute-changed (element name old new)
  (cond ((eq name (load-time-value (intern-name "id")))
         (let ((doc (node-document element)))
           (when (and doc (document-id-table doc))
             (setf (document-id-table doc) nil)))
         (setf (element-id element) new))
        ((eq name (load-time-value (intern-name "class")))
         (setf (element-classes element) :unknown))
        ((eq name (load-time-value (intern-name "href")))
         (let ((doc (node-document element)))
           (when doc (setf (document-base-cache doc) :unknown)))))
  (notify element :attribute name old new))

(defun set-attribute (element name value &optional namespace prefix local-name)
  (let* ((name (intern-name name))
         (a (dolist (a (element-attributes element))
              (when (eq (attr-name a) name) (return a)))))
    (cond (a
           (let ((old (attr-value a)))
             (setf (attr-value a) value)
             (attribute-changed element name old value)))
          (t
           (setf (element-attributes element)
                 (nconc (element-attributes element)
                        (list (%make-attr name value namespace prefix
                                          (and local-name (intern-name local-name))))))
           (attribute-changed element name nil value)))
    value))

(defun remove-attribute (element name)
  (let* ((name (intern-name name))
         (a (dolist (a (element-attributes element))
              (when (eq (attr-name a) name) (return a)))))
    (when a
      (setf (element-attributes element) (delete a (element-attributes element)))
      (attribute-changed element name (attr-value a) nil))
    nil))

(defun element-class-list (element)
  "The class names of ELEMENT as a list of interned strings."
  (let ((classes (element-classes element)))
    (if (eq classes :unknown)
        (setf (element-classes element)
              (let ((value (get-attribute element "class")))
                (and value
                     (mapcar #'intern-name (split-ascii-whitespace value)))))
        classes)))

;;; ---- traversal

(defmacro do-children ((var node &optional result) &body body)
  "Run BODY for each child of NODE.  The child may be removed in BODY."
  (let ((next (gensym "NEXT")))
    `(do* ((,var (node-first-child ,node) ,next)
           (,next (and ,var (node-next-sibling ,var)) (and ,var (node-next-sibling ,var))))
          ((null ,var) ,result)
       ,@body)))

(defun next-skipping-children (node root)
  "The node after NODE and its descendants in tree order, within ROOT."
  (loop
    (when (eq node root) (return nil))
    (when (node-next-sibling node) (return (node-next-sibling node)))
    (setf node (node-parent node))
    (when (null node) (return nil))))

(declaim (inline next-in-tree))
(defun next-in-tree (node root)
  "The node after NODE in tree order within the subtree of ROOT, or NIL."
  (or (node-first-child node)
      (next-skipping-children node root)))

(defmacro do-descendants ((var root &optional result) &body body)
  "Run BODY for each descendant of ROOT (not ROOT itself) in tree order."
  (let ((r (gensym "ROOT")))
    `(let ((,r ,root))
       (do ((,var (node-first-child ,r) (next-in-tree ,var ,r)))
           ((null ,var) ,result)
         ,@body))))

(defmacro do-ancestors ((var node &optional result) &body body)
  `(do ((,var (node-parent ,node) (node-parent ,var)))
       ((null ,var) ,result)
     ,@body))

(defun children (node)
  (let ((list '()))
    (do-children (child node) (push child list))
    (nreverse list)))

(defun child-elements (node)
  (let ((list '()))
    (do-children (child node) (when (element-p child) (push child list)))
    (nreverse list)))

(defun child-count (node)
  (let ((n 0))
    (do-children (child node) (incf n))
    n))

(defun node-index (node)
  "The position of NODE among its siblings."
  (let ((i 0))
    (do ((sibling (node-previous-sibling node) (node-previous-sibling sibling)))
        ((null sibling) i)
      (incf i))))

(defun first-element-child (node)
  (do ((child (node-first-child node) (node-next-sibling child)))
      ((null child) nil)
    (when (element-p child) (return child))))

(defun last-element-child (node)
  (do ((child (node-last-child node) (node-previous-sibling child)))
      ((null child) nil)
    (when (element-p child) (return child))))

(defun next-element-sibling (node)
  (do ((sibling (node-next-sibling node) (node-next-sibling sibling)))
      ((null sibling) nil)
    (when (element-p sibling) (return sibling))))

(defun previous-element-sibling (node)
  (do ((sibling (node-previous-sibling node) (node-previous-sibling sibling)))
      ((null sibling) nil)
    (when (element-p sibling) (return sibling))))

(defun parent-element (node)
  (let ((parent (node-parent node)))
    (and (element-p parent) parent)))

(defun node-root (node)
  (loop while (node-parent node) do (setf node (node-parent node)))
  node)

(defun shadow-root-host (node)
  "The host of NODE when it is a shadow root, or NIL (a template's content
is a fragment with a host too, but not a shadow root)."
  (and (document-fragment-p node)
       (let ((host (document-fragment-host node)))
         (and host (eq (getf (node-plist host) :shadow-root) node) host))))

(defun connected-p (node)
  "True when NODE is connected (DOM): its shadow-including root is a document."
  (let ((root (node-root node)))
    (loop for host = (shadow-root-host root)
          while host
          do (setf root (node-root host)))
    (document-p root)))

(defun contains-p (ancestor node)
  "True when NODE is ANCESTOR or one of its descendants."
  (loop while node
        do (when (eq node ancestor) (return t))
           (setf node (node-parent node))))

;;; ---- the top layer and inertness (HTML Standard, "the top layer", "inert")

(defun top-layer (document)
  "The elements of DOCUMENT's top layer that are in it, lowest first
(modal dialogs; clairn/script keeps the list in the plist of the document)."
  (let ((list (getf (node-plist document) :top-layer)))
    (if (every (lambda (e) (eq (node-root e) document)) list)
        list
        (remove-if-not (lambda (e) (eq (node-root e) document)) list))))

(defun blocking-modal (document)
  "The topmost modal dialog of DOCUMENT, which makes the rest of it inert; or NIL."
  (let ((found nil))
    (dolist (e (top-layer document) found)
      (when (getf (node-plist e) :modal) (setf found e)))))

(defun inert-p (node)
  "True when NODE is inert: inside an element with the inert attribute, or
outside the modal dialog that blocks its document."
  (let ((modal (let ((d (node-document node)))
                 (and d (getf (node-plist d) :top-layer) (blocking-modal d))))
        (inside-modal nil))
    (do ((n node))
        ((null n) (and modal (not inside-modal)))
      (when (element-p n)
        (when (eq n modal) (setf inside-modal t))
        (when (and (not inside-modal) (has-attribute n "inert"))
          (return t)))
      (setf n (if (and (document-fragment-p n) (document-fragment-host n))
                  (document-fragment-host n)
                  (node-parent n))))))

;;; ---- tree mutation

(defun set-document-recursively (node document)
  (let ((old (node-document node)))
    (unless (eq old document)
      (flet ((adopt (n)
               ;; a node that has no object yet keeps the realm of the
               ;; document it was made in (its creation realm)
               (when (and old (null (node-js n))
                          (null (getf (node-plist n) :creation-document)))
                 (setf (getf (node-plist n) :creation-document) old))
               (setf (node-document n) document)))
        (adopt node)
        (do-descendants (d node) (adopt d))))))

(defun adopt-node (node document)
  (when (node-parent node) (remove-child (node-parent node) node))
  (set-document-recursively node document)
  node)

(defun base-element-p (node)
  (and (element-p node) (eq (element-local-name node) (load-time-value (intern-name "base")))))

(defun note-tree-change (parent node insertedp)
  "NODE was inserted into PARENT (INSERTEDP) or removed from it."
  (let ((doc (owner-document parent)))
    (when doc
      (setf (document-id-table doc) nil
            (document-title-cache doc) nil)
      ;; (the first base element changes only when a base element comes,
      ;; or when the one found goes)
      (let ((cached (document-base-cache doc)))
        (unless (eq cached :unknown)
          (when (if insertedp
                    (or (base-element-p node)
                        (do-descendants (d node) (when (base-element-p d) (return t))))
                    (and cached (or (eq node cached) (contains-p node cached))))
            (setf (document-base-cache doc) :unknown)))))))

(defun %link-before (parent node reference)
  (let ((previous (if reference
                      (node-previous-sibling reference)
                      (node-last-child parent))))
    (setf (node-parent node) parent
          (node-previous-sibling node) previous
          (node-next-sibling node) reference)
    (if previous
        (setf (node-next-sibling previous) node)
        (setf (node-first-child parent) node))
    (if reference
        (setf (node-previous-sibling reference) node)
        (setf (node-last-child parent) node))))

(defun insert-before (parent node reference)
  "Insert NODE into PARENT before the child REFERENCE (NIL: at the end).
A document fragment gives its children instead."
  (cond
    ((document-fragment-p node)
     (let ((kids (children node)))
       (dolist (kid kids)
         (remove-child node kid)
         (insert-before parent kid reference))))
    (t
     (when (eq node reference)
       (setf reference (node-next-sibling node)))
     (when (node-parent node)
       (remove-child (node-parent node) node)
       ;; (what ran before the removal may have put NODE elsewhere, moved
       ;; REFERENCE, or put PARENT inside NODE)
       (when (node-parent node)
         (unlink-child (node-parent node) node))
       (when (contains-p node parent)
         (return-from insert-before node))
       (when (and reference (not (eq (node-parent reference) parent)))
         (setf reference nil)))
     (let ((doc (owner-document parent)))
       (unless (eq (node-document node) doc)
         (set-document-recursively node doc)))
     (%link-before parent node reference)
     (note-tree-change parent node t)
     (notify parent :insert node)))
  node)

(defun append-child (parent node)
  (insert-before parent node nil))

(defun remove-child (parent node)
  (assert (eq (node-parent node) parent))
  (notify-before-removal parent node)
  ;; (the scripts that ran may have taken it away already)
  (when (eq (node-parent node) parent)
    (unlink-child parent node))
  node)

(defun unlink-child (parent node)
  "Take NODE out of its parent PARENT."
  (let ((previous (node-previous-sibling node))
        (next (node-next-sibling node)))
    (if previous
        (setf (node-next-sibling previous) next)
        (setf (node-first-child parent) next))
    (if next
        (setf (node-previous-sibling next) previous)
        (setf (node-last-child parent) previous))
    (setf (node-parent node) nil
          (node-previous-sibling node) nil
          (node-next-sibling node) nil)
    (note-tree-change parent node nil)
    (notify parent :remove node previous next))
  node)

(defun remove-node (node)
  (when (node-parent node)
    (remove-child (node-parent node) node))
  node)

(defun replace-child (parent new old)
  (let ((reference (node-next-sibling old)))
    (when (eq reference new) (setf reference (node-next-sibling new)))
    (remove-child parent old)
    (when (and reference (not (eq (node-parent reference) parent)))
      (setf reference nil))
    (insert-before parent new reference)
    old))

(defun remove-all-children (node)
  (when (node-first-child node)
    (notify-before-removal node nil))
  (loop while (node-first-child node)
        do (unlink-child node (node-first-child node))))

(defun clone-node (node &optional deep (document (owner-document node)))
  (let ((copy
          (etypecase node
            (element
             (let ((e (make-element document (element-local-name node)
                                    :namespace (element-namespace node)
                                    :prefix (element-prefix node)
                                    :attributes (mapcar #'copy-attr (element-attributes node)))))
               (when (and deep (element-template-content node))
                 (do-children (child (element-template-content node))
                   (append-child (element-template-content e)
                                 (clone-node child t document))))
               e))
            (text (let ((tx (make-text document (text-data node))))
                    (setf (text-cdata tx) (text-cdata node))
                    tx))
            (comment (make-comment document (comment-data node)))
            (processing-instruction
             (make-processing-instruction document (processing-instruction-target node)
                                          (processing-instruction-data node)))
            (doctype (make-doctype document (doctype-name node)
                                   (doctype-public-id node) (doctype-system-id node)))
            (document-fragment (make-document-fragment document))
            (document (let ((d (make-document :url (document-url node)
                                              :mode (document-mode node)
                                              :encoding (document-encoding node)
                                              :content-type (document-content-type node))))
                        (setf document d)
                        d)))))
    (when deep
      (do-children (child node)
        (append-child copy (clone-node child t document))))
    copy))

;;; ---- text

(defun text-content (node)
  "The concatenated data of the text nodes in NODE."
  (cond ((character-data-p node) (character-data-data node))
        (t
         (let ((first (node-first-child node)))
           (cond ((null first) "")
                 ((and (text-p first) (null (node-next-sibling first)))
                  (text-data first))
                 (t
                  (with-output-to-string (out)
                    (do-descendants (d node)
                      (when (text-p d) (write-string (text-data d) out))))))))))

(defun set-text-content (node string)
  (cond ((character-data-p node)
         (let ((old (character-data-data node)))
           (setf (character-data-data node) string)
           (notify node :text old)))
        (t
         (remove-all-children node)
         (when (plusp (length string))
           (append-child node (make-text (owner-document node) string)))))
  string)

;;; ---- lookup

(defun document-element (document)
  (first-element-child document))

(defun document-doctype (document)
  (do-children (child document)
    (when (doctype-p child) (return child))))

(defun child-named (node name)
  (and node
       (do-children (child node)
         (when (element-named-p child name) (return child)))))

(defun document-head (document)
  (child-named (document-element document) (load-time-value (intern-name "head"))))

(defun document-body (document)
  (let ((root (document-element document)))
    (and root
         (do-children (child root)
           (when (or (element-named-p child (load-time-value (intern-name "body")))
                     (element-named-p child (load-time-value (intern-name "frameset"))))
             (return child))))))

(defun document-title (document)
  (or (document-title-cache document)
      (setf (document-title-cache document)
            (let* ((root (document-element document))
                   (title (if (and root (eq (element-namespace root) :svg)
                                   (string= (element-local-name root) "svg"))
                              ;; an SVG document: the title child of its svg
                              (do-children (d root)
                                (when (and (element-p d) (eq (element-namespace d) :svg)
                                           (string= (element-local-name d) "title"))
                                  (return d)))
                              (do-descendants (d document)
                                (when (element-named-p d (load-time-value (intern-name "title")))
                                  (return d))))))
              (if title
                  (collapse-ascii-whitespace (text-content title))
                  "")))))

(defun document-base-element (document)
  "The first base element with an href attribute in DOCUMENT, or NIL
\(kept until the tree or an href attribute changes)."
  (let ((cached (document-base-cache document)))
    (if (eq cached :unknown)
        (setf (document-base-cache document)
              (do-descendants (d document)
                (when (and (element-p d)
                           (string= (element-local-name d) "base")
                           (get-attribute d "href"))
                  (return d))))
        cached)))

(defun ensure-id-table (document)
  (or (document-id-table document)
      (let ((table (make-hash-table :test 'equal)))
        (do-descendants (d document)
          (when (and (element-p d) (element-id d))
            (unless (gethash (element-id d) table)
              (setf (gethash (element-id d) table) d))))
        (setf (document-id-table document) table))))

(defun get-element-by-id (root id)
  "The first element with the id ID in ROOT (a document or any node)."
  (if (document-p root)
      (values (gethash id (ensure-id-table root)))
      (do-descendants (d root)
        (when (and (element-p d) (element-id d) (string= (element-id d) id))
          (return d)))))

(defun find-element (root predicate)
  "The first descendant element of ROOT that satisfies PREDICATE."
  (do-descendants (d root)
    (when (and (element-p d) (funcall predicate d)) (return d))))

(defun find-elements (root predicate)
  (let ((list '()))
    (do-descendants (d root)
      (when (and (element-p d) (funcall predicate d)) (push d list)))
    (nreverse list)))

(defun get-elements-by-tag-name (root name)
  (if (string= name "*")
      (find-elements root (constantly t))
      (let ((name (intern-name (ascii-downcase name))))
        (find-elements root (lambda (e) (eq (element-local-name e) name))))))

(defun get-elements-by-class-name (root names)
  (let ((names (mapcar #'intern-name (split-ascii-whitespace names))))
    (and names
         (find-elements root (lambda (e)
                               (let ((classes (element-class-list e)))
                                 (every (lambda (n) (member n classes :test #'eq)) names)))))))

;;; ---- serialization (HTML Standard, "serializing HTML fragments")

(defun escape-html-text (string out &optional attribute-mode)
  (declare (string string))
  (loop for c across string
        do (case c
             (#\& (write-string "&amp;" out))
             (#\NO-BREAK_SPACE (write-string "&nbsp;" out))
             (#\" (if attribute-mode (write-string "&quot;" out) (write-char c out)))
             (#\< (if attribute-mode (write-char c out) (write-string "&lt;" out)))
             (#\> (if attribute-mode (write-char c out) (write-string "&gt;" out)))
             (t (write-char c out)))))

(defun void-element-name-p (name)
  (member name '("area" "base" "basefont" "bgsound" "br" "col" "embed" "frame" "hr"
                 "img" "input" "keygen" "link" "meta" "param" "source" "track" "wbr")
          :test #'string=))

(defun raw-text-parent-p (node)
  (and (html-element-p node)
       (member (element-local-name node)
               '("style" "script" "xmp" "iframe" "noembed" "noframes" "plaintext")
               :test #'string=)))

(defun serialize-attr-name (a)
  (case (attr-namespace a)
    ((nil) (attr-name a))
    (:xml (concat "xml:" (or (attr-local-name a) (attr-name a))))
    (:xmlns (if (string= (or (attr-local-name a) (attr-name a)) "xmlns")
                "xmlns"
                (concat "xmlns:" (or (attr-local-name a) (attr-name a)))))
    (:xlink (concat "xlink:" (or (attr-local-name a) (attr-name a))))
    (t (attr-name a))))

(defun serialize-node (node out)
  "Write the HTML serialization of NODE and its descendants to OUT."
  ;; iterative: a stack of nodes and closing-tag strings
  (let ((stack (list node)))
    (loop while stack
          do (let ((item (pop stack)))
               (etypecase item
                 (string (write-string "</" out) (write-string item out) (write-char #\> out))
                 (element
                  (let ((name (if (member (element-namespace item) '(:html :svg :mathml))
                                  (element-local-name item)
                                  (element-tag-name item))))
                    (write-char #\< out)
                    (write-string name out)
                    (dolist (a (element-attributes item))
                      (write-char #\Space out)
                      (write-string (serialize-attr-name a) out)
                      (write-string "=\"" out)
                      (escape-html-text (attr-value a) out t)
                      (write-char #\" out))
                    (write-char #\> out)
                    (unless (and (eq (element-namespace item) :html)
                                 (void-element-name-p name))
                      (push name stack)
                      (let ((source (or (element-template-content item) item)))
                        (do ((child (node-last-child source) (node-previous-sibling child)))
                            ((null child))
                          (push child stack))))))
                 (text
                  (if (raw-text-parent-p (node-parent item))
                      (write-string (text-data item) out)
                      (escape-html-text (text-data item) out)))
                 (comment
                  (write-string "<!--" out)
                  (write-string (comment-data item) out)
                  (write-string "-->" out))
                 (processing-instruction
                  (write-string "<?" out)
                  (write-string (processing-instruction-target item) out)
                  (write-char #\Space out)
                  (write-string (processing-instruction-data item) out)
                  (write-char #\> out))
                 (doctype
                  (write-string "<!DOCTYPE " out)
                  (write-string (doctype-name item) out)
                  (write-char #\> out))
                 ((or document document-fragment)
                  (do ((child (node-last-child item) (node-previous-sibling child)))
                      ((null child))
                    (push child stack))))))))

(defun outer-html (node)
  (with-output-to-string (out) (serialize-node node out)))

(defun inner-html (node)
  (with-output-to-string (out)
    (do-children (child (or (and (element-p node) (element-template-content node)) node))
      (serialize-node child out))))

;;; ---- the tree dump of html5lib-tests (tree-construction/README.md)

(defun dump-tree (root &optional (out *standard-output*))
  "Write the tree under ROOT in the format of the html5lib tree
construction tests: one node a line, \"| \" and two spaces a level."
  (let ((stack '()))
    (flet ((push-children (node depth)
             (do ((child (node-last-child node) (node-previous-sibling child)))
                 ((null child))
               (push (cons child depth) stack)))
           (indent (depth)
             (write-string "| " out)
             (dotimes (i depth) (write-string "  " out))))
      (push-children root 0)
      (loop while stack
            do (destructuring-bind (node . depth) (pop stack)
                 (cond
                   ((eq node :content)
                    (indent depth) (write-string "content" out) (terpri out))
                   (t
                    (indent depth)
                    (etypecase node
                      (doctype
                       (write-string "<!DOCTYPE " out)
                       (write-string (doctype-name node) out)
                       (when (or (plusp (length (doctype-public-id node)))
                                 (plusp (length (doctype-system-id node))))
                         (format out " \"~A\" \"~A\"" (doctype-public-id node)
                                 (doctype-system-id node)))
                       (write-char #\> out) (terpri out))
                      (comment
                       (format out "<!-- ~A -->~%" (comment-data node)))
                      (processing-instruction
                       (format out "<?~A ~A>~%" (processing-instruction-target node)
                               (processing-instruction-data node)))
                      (text
                       (format out "\"~A\"~%" (text-data node)))
                      (element
                       (write-char #\< out)
                       (case (element-namespace node)
                         (:svg (write-string "svg " out))
                         (:mathml (write-string "math " out)))
                       (write-string (element-local-name node) out)
                       (write-char #\> out) (terpri out)
                       (let ((template (element-template-content node)))
                         (when template
                           (push-children template (+ depth 2))
                           (push (cons :content (1+ depth)) stack)))
                       (unless (element-template-content node)
                         (push-children node (1+ depth)))
                       (let ((attrs (sort (mapcar (lambda (a)
                                                    (cons (case (attr-namespace a)
                                                            (:xlink (concat "xlink " (attr-local-name a)))
                                                            (:xml (concat "xml " (attr-local-name a)))
                                                            (:xmlns (concat "xmlns " (attr-local-name a)))
                                                            (t (attr-name a)))
                                                          (attr-value a)))
                                                  (element-attributes node))
                                          #'string< :key #'car)))
                         ;; attributes come before the children: print them now
                         (dolist (a attrs)
                           (indent (1+ depth))
                           (format out "~A=\"~A\"~%" (car a) (cdr a))))))))))))
  (values))
