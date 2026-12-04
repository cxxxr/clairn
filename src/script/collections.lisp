;;;; NodeList, HTMLCollection, NamedNodeMap and Attr, DOMTokenList, DOMStringMap.

(defpackage :clairn/script/collections
  (:use :cl :clairn/util)
  (:import-from :clairn/script/host #:*dom-version* #:*window* #:window-document)
  (:import-from :clairn/script/binding #:attr-ref #:definterface #:dom-throw #:js-type-error #:str
                #:unwrap #:wclass #:wrap)
  (:import-from :clairn/script/node #:child-nodes-collection #:children-collection
                #:class-name-collection #:defmixin #:document-base #:forget-attr-owner
                #:html-document-p #:make-attr-wrapper #:named-collection #:namespace-from-uri
                #:namespace-uri #:node-owner #:static-node-list #:tag-name-collection
                #:tag-name-ns-collection)
  (:import-from :clairn/dom #:attr #:attr-local-name #:attr-name #:attr-namespace #:attr-prefix
                #:attr-value #:child-elements #:children #:document #:document-mode #:element
                #:element-attributes #:element-class-list #:element-id #:element-local-name
                #:element-namespace #:element-p #:element-prefix #:find-attr #:find-elements
                #:get-attribute #:has-attribute #:intern-name #:node #:node-document #:node-plist
                #:remove-attribute #:set-attribute)
  (:import-from :clairn/js #:host-object-data #:js-string #:lisp-string #:make-host-object
                #:property #:value-to-boolean)
  (:import-from :clairn/url)
  (:export #:attach-attr-node #:attr-lookup-name #:attr-qualified-name #:attr-ref-attr #:attr-ref-p
           #:cached-collection #:collection #:collection-get-hook #:collection-keys-hook
           #:collection-root #:collection-vector #:detach-attr #:element-token-list #:find-attr-ns))
(in-package :clairn/script/collections)

;;; ---- collections of nodes

(defstruct collection
  (root nil)
  (compute nil)              ; function (root) -> list of nodes; NIL: static
  (items #() :type simple-vector)
  (version -1))

(defun collection-vector (c)
  (declare (type collection c))
  (let ((compute (collection-compute c)))
    (when compute
      (let ((version *dom-version*))
        (unless (eql version (collection-version c))
          (setf (collection-items c) (coerce (funcall compute (collection-root c)) 'simple-vector)
                (collection-version c) version))))
    (collection-items c)))

(defun collection-ref (c index)
  (let ((v (collection-vector c)))
    (if (and (integerp index) (< -1 index (length v))) (svref v index) nil)))

(defun collection-get-hook (object key)
  (if (integerp key)
      (let ((node (collection-ref (host-object-data object) key)))
        (if node (wrap node) :absent))
      :absent))

(defun collection-keys-hook (object)
  (loop for i from 0 below (length (collection-vector (host-object-data object)))
        collect i))

(defun collection-named-item (c name)
  (and (plusp (length name))
       (find-if (lambda (e)
                  (and (element-p e)
                       (or (equal (element-id e) name)
                           (and (eq (element-namespace e) :html)
                                (equal (get-attribute e "name") name)))))
                (collection-vector c))))

(definterface "NodeList" (:type collection :get #'collection-get-hook
                          ;; an index cannot be set
                          :set (lambda (object key value)
                                 (declare (ignore object value))
                                 (integerp key))
                          :own-keys #'collection-keys-hook)
  (:get "length" :num (c) (length (collection-vector c)))
  (:method "item" :node (c (index :int)) (collection-ref c index)))

(definterface "HTMLCollection"
    (:type collection
     :get (lambda (object key)
            (if (integerp key)
                (collection-get-hook object key)
                (let ((e (collection-named-item (host-object-data object) (lisp-string key))))
                  (if e (wrap e) :absent))))
     :set (lambda (object key value)
            (declare (ignore object value))
            (integerp key))
     ;; (the ids and names are own properties too, but not enumerable ones,
     ;; which the hooks cannot say: docs/js-engine-requests.md)
     :own-keys #'collection-keys-hook)
  (:get "length" :num (c) (length (collection-vector c)))
  (:method "item" :node (c (index :int)) (collection-ref c index))
  (:method "namedItem" :node (c (name :str)) (collection-named-item c name)))

(defun static-node-list (nodes)
  (make-host-object (wclass "NodeList")
                    (make-collection :items (coerce nodes 'simple-vector))))

(defun live-collection (class root compute)
  (make-host-object (wclass class) (make-collection :root root :compute compute)))

(defun cached-collection (node key class compute)
  (or (getf (node-plist node) key)
      (setf (getf (node-plist node) key) (live-collection class node compute))))

(defun child-nodes-collection (node)
  (cached-collection node :child-nodes "NodeList" #'children))

(defun children-collection (node)
  (cached-collection node :children "HTMLCollection" #'child-elements))

(defun tag-name-collection (root name)
  (live-collection
   "HTMLCollection" root
   (if (string= name "*")
       (lambda (root) (find-elements root (constantly t)))
       (let ((lower (ascii-downcase name)))
         ;; the qualified name is compared (lowercased for HTML elements)
         (flet ((qualified-name-is (e wanted)
                  (let ((prefix (element-prefix e)) (local (element-local-name e)))
                    (if prefix
                        (and (= (length wanted) (+ (length prefix) 1 (length local)))
                             (string= wanted (concat prefix ":" local)))
                        (string= wanted local)))))
           (lambda (root)
             (find-elements root
                            (lambda (e)
                              (qualified-name-is e (if (eq (element-namespace e) :html)
                                                       lower
                                                       name))))))))))

(defun tag-name-ns-collection (root ns name)
  (let ((namespace (if (equal ns "*") :any (or (namespace-from-uri ns) :none)))
        (name (if (string= name "*") nil (intern-name name))))
    (live-collection
     "HTMLCollection" root
     (lambda (root)
       (find-elements root
                      (lambda (e)
                        (and (or (eq namespace :any) (equal (element-namespace e) namespace))
                             (or (null name) (eq (element-local-name e) name)))))))))

(defun class-name-collection (root names)
  (let ((names (mapcar #'intern-name (split-ascii-whitespace names))))
    (live-collection
     "HTMLCollection" root
     (lambda (root)
       (and names
            (let ((quirks (eq (document-mode (node-owner root)) :quirks)))
              (find-elements
               root
               (lambda (e)
                 (let ((classes (element-class-list e)))
                   (every (lambda (n)
                            (if quirks
                                (member n classes :test #'ascii-equal)
                                (member n classes :test #'eq)))
                          names))))))))))

(defun named-collection (document kind)
  (cached-collection
   document kind "HTMLCollection"
   (flet ((named (&rest names)
            (lambda (root)
              (find-elements root (lambda (e)
                                    (and (eq (element-namespace e) :html)
                                         (member (element-local-name e) names
                                                 :test #'string=)))))))
     (ecase kind
       (:images (named "img"))
       (:embeds (named "embed"))
       (:forms (named "form"))
       (:scripts (named "script"))
       (:links (lambda (root)
                 (find-elements root (lambda (e)
                                       (and (member (element-local-name e) '("a" "area")
                                                    :test #'string=)
                                            (has-attribute e "href"))))))
       (:anchors (lambda (root)
                   (find-elements root (lambda (e)
                                         (and (string= (element-local-name e) "a")
                                              (has-attribute e "name"))))))))))

(defmixin ("Element")
  (:method "getElementsByTagName" :any (e (name :str)) (tag-name-collection e name))
  (:method "getElementsByTagNameNS" :any (e (ns :str?) (name :str))
    (tag-name-ns-collection e ns name))
  (:method "getElementsByClassName" :any (e (names :str)) (class-name-collection e names)))

;;; ---- Attr and NamedNodeMap

(defstruct attr-ref attr element)

(defun forget-attr-owner (wrapper)
  "The Attr object WRAPPER is no longer an attribute of an element."
  (setf (attr-ref-element (host-object-data wrapper)) nil))

(defun make-attr-wrapper (attr element)
  "The Attr object of ATTR of ELEMENT (the same object each time)."
  (or (and element (cdr (assoc attr (getf (node-plist element) :attr-wrappers))))
      (let ((o (make-host-object (wclass "Attr") (make-attr-ref :attr attr :element element))))
        (when element
          (push (cons attr o) (getf (node-plist element) :attr-wrappers)))
        o)))

(defun attr-qualified-name (attr)
  (if (and (attr-namespace attr) (attr-prefix attr))
      (concat (attr-prefix attr) ":" (or (attr-local-name attr) (attr-name attr)))
      (attr-name attr)))

(definterface "Attr" (:type attr-ref)
  (:get "name" :str (a) (attr-name (attr-ref-attr a)))
  (:get "nodeName" :str (a) (attr-name (attr-ref-attr a)))
  (:get "localName" :str (a)
    (or (attr-local-name (attr-ref-attr a)) (attr-name (attr-ref-attr a))))
  (:get "namespaceURI" :str (a) (namespace-uri (attr-namespace (attr-ref-attr a))))
  (:get "prefix" :str (a) (attr-prefix (attr-ref-attr a)))
  (:get "value" :str (a) (attr-value (attr-ref-attr a)))
  (:set "value" (a (v :str)) (set-attr-ref-value a v))
  (:get "nodeValue" :str (a) (attr-value (attr-ref-attr a)))
  (:set "nodeValue" (a (v :lstr)) (set-attr-ref-value a v))
  (:get "textContent" :str (a) (attr-value (attr-ref-attr a)))
  (:set "textContent" (a (v :lstr)) (set-attr-ref-value a v))
  (:get "ownerElement" :node (a) (attr-ref-element a))
  (:get "baseURI" :str (a)
    (let ((base (document-base (if (attr-ref-element a)
                                   (node-owner (attr-ref-element a))
                                   (window-document *window*)))))
      (cond ((null base) "about:blank")
            ((stringp base) base)
            (t (clairn/url:url-string base)))))
  (:get "ownerDocument" :node (a)
    (if (attr-ref-element a) (node-document (attr-ref-element a)) (window-document *window*)))
  (:get "specified" :bool (a) t)
  (:get "nodeType" :num (a) 2))

(defun set-attr-ref-value (ref value)
  (let ((attr (attr-ref-attr ref)) (element (attr-ref-element ref)))
    (if (and element (member attr (element-attributes element)))
        (set-attribute element (attr-name attr) value)
        (setf (attr-value attr) value))))

(defun attach-attr-node (element value)
  "setAttributeNode: the Attr VALUE becomes an attribute of ELEMENT.
Returns the Attr it replaces, or null."
  (let ((ref (unwrap value)))
    (unless (attr-ref-p ref) (js-type-error "The argument is not an Attr"))
    (when (and (attr-ref-element ref) (not (eq (attr-ref-element ref) element)))
      (dom-throw "InUseAttributeError" "The attribute is in use by another element"))
    (let* ((attr (attr-ref-attr ref))
           (old (find-if (lambda (a) (and (eq (attr-name a) (attr-name attr))
                                          (eq (attr-namespace a) (attr-namespace attr))))
                         (element-attributes element))))
      (cond ((eq old attr) value)
            (t
             (let ((old-wrapper (if old (make-attr-wrapper old element) :null)))
               (when old
                 (let ((ref (unwrap old-wrapper)))
                   (setf (attr-ref-element ref) nil))
                 (setf (getf (node-plist element) :attr-wrappers)
                       (remove old (getf (node-plist element) :attr-wrappers) :key #'car))
                 (setf (element-attributes element) (remove old (element-attributes element))))
               ;; add through SET-ATTRIBUTE (which notifies), then put ATTR itself there
               (set-attribute element (attr-name attr) (attr-value attr)
                              (attr-namespace attr) (attr-prefix attr) (attr-local-name attr))
               (let ((new (find (attr-name attr) (element-attributes element)
                                :key #'attr-name :test #'eq)))
                 (setf (element-attributes element)
                       (substitute attr new (element-attributes element))))
               (setf (attr-ref-element ref) element)
               (push (cons attr value) (getf (node-plist element) :attr-wrappers))
               old-wrapper))))))

(defun detach-attr (element attr)
  "Remove ATTR from ELEMENT; its Attr object."
  (let ((wrapper (make-attr-wrapper attr element)))
    (remove-attribute element (attr-name attr))
    (setf (attr-ref-element (unwrap wrapper)) nil)
    (setf (getf (node-plist element) :attr-wrappers)
          (remove attr (getf (node-plist element) :attr-wrappers) :key #'car))
    wrapper))

(defun find-attr-ns (element ns local)
  (let ((namespace (namespace-from-uri ns)))
    (find-if (lambda (a)
               (and (equal (attr-namespace a) namespace)
                    (string= (or (attr-local-name a) (attr-name a)) local)))
             (element-attributes element))))

(defun attr-lookup-name (element name)
  (if (and (eq (element-namespace element) :html)
           (html-document-p (node-owner element)))
      (ascii-downcase name)
      name))

(definterface "NamedNodeMap"
    (:type element
     :get (lambda (object key)
            (let ((element (host-object-data object)))
              (if (integerp key)
                  (let ((a (nth key (element-attributes element))))
                    (if a (make-attr-wrapper a element) :absent))
                  (let ((a (find-attr element (lisp-string key))))
                    (if a (make-attr-wrapper a element) :absent)))))
     :own-keys (lambda (object)
                 (let ((attrs (element-attributes (host-object-data object))))
                   (append (loop for i from 0 below (length attrs) collect i)
                           (mapcar #'attr-name attrs)))))
  (:get "length" :num (e) (length (element-attributes e)))
  (:method "item" :any (e (index :int))
    (let ((a (and (>= index 0) (nth index (element-attributes e)))))
      (if a (make-attr-wrapper a e) :null)))
  (:method "getNamedItem" :any (e (name :str))
    (let ((a (find-attr e (attr-lookup-name e name))))
      (if a (make-attr-wrapper a e) :null)))
  (:method "getNamedItemNS" :any (e (ns :str?) (local :str))
    (let ((a (find-attr-ns e ns local)))
      (if a (make-attr-wrapper a e) :null)))
  (:method "setNamedItem" :any (e attr) (attach-attr-node e attr))
  (:method "setNamedItemNS" :any (e attr) (attach-attr-node e attr))
  (:method "removeNamedItem" :any (e (name :str))
    (let ((a (find-attr e (attr-lookup-name e name))))
      (unless a (dom-throw "NotFoundError" "No attribute named ~A" name))
      (detach-attr e a)))
  (:method "removeNamedItemNS" :any (e (ns :str?) (local :str))
    (let ((a (find-attr-ns e ns local)))
      (unless a (dom-throw "NotFoundError" "No attribute named ~A" local))
      (detach-attr e a))))

;;; ---- DOMTokenList

(defstruct token-list element attribute supported)

(defun token-list-tokens (tl)
  (let ((value (get-attribute (token-list-element tl) (token-list-attribute tl))))
    (if value
        (remove-duplicates (split-ascii-whitespace value) :test #'string= :from-end t)
        '())))

(defun set-token-list (tl tokens)
  (set-attribute (token-list-element tl) (token-list-attribute tl) (join-strings tokens " ")))

(defun check-token (token)
  (when (zerop (length token))
    (dom-throw "SyntaxError" "The token must not be empty"))
  (when (find-if #'ascii-whitespace-p token)
    (dom-throw "InvalidCharacterError" "The token must not contain whitespace"))
  token)

(defun element-token-list (element attribute &optional supported)
  (let ((key (if (string= attribute "class") :class-list (intern-name attribute))))
    (or (getf (node-plist element) key)
        (setf (getf (node-plist element) key)
              (make-host-object (wclass "DOMTokenList")
                                (make-token-list :element element :attribute attribute
                                                 :supported supported))))))

(definterface "DOMTokenList"
    (:type token-list
     :get (lambda (object key)
            (if (integerp key)
                (let ((token (nth key (token-list-tokens (host-object-data object)))))
                  (if token (js-string token) :absent))
                :absent))
     :own-keys (lambda (object)
                 (loop for i from 0
                       for nil in (token-list-tokens (host-object-data object))
                       collect i)))
  (:get "length" :num (tl) (length (token-list-tokens tl)))
  (:get "value" :str (tl)
    (or (get-attribute (token-list-element tl) (token-list-attribute tl)) ""))
  (:set "value" (tl (v :str))
    (set-attribute (token-list-element tl) (token-list-attribute tl) v))
  (:method "toString" :str (tl)
    (or (get-attribute (token-list-element tl) (token-list-attribute tl)) ""))
  (:method "item" :str (tl (index :int))
    (and (>= index 0) (nth index (token-list-tokens tl))))
  (:method "contains" :bool (tl (token :str))
    (if (string= (token-list-attribute tl) "class")
        (member (intern-name token) (element-class-list (token-list-element tl)) :test #'eq)
        (member token (token-list-tokens tl) :test #'string=)))
  (:method "add" :void (tl &rest tokens)
    (let* ((tokens (mapcar (lambda (v) (check-token (str v))) tokens))
           (old (token-list-tokens tl))
           (new old))
      (dolist (token tokens)
        (unless (member token new :test #'string=)
          (setf new (append new (list token)))))
      ;; the update steps: always, unless there is no attribute and nothing to add
      (when (or new (get-attribute (token-list-element tl) (token-list-attribute tl)))
        (set-token-list tl new))))
  (:method "remove" :void (tl &rest tokens)
    (let* ((tokens (mapcar (lambda (v) (check-token (str v))) tokens))
           (old (token-list-tokens tl))
           (new (remove-if (lambda (x) (member x tokens :test #'string=)) old)))
      (when (get-attribute (token-list-element tl) (token-list-attribute tl))
        (set-token-list tl new))))
  (:method "toggle" :bool (tl (token :str) &optional force)
    (check-token token)
    (let* ((old (token-list-tokens tl))
           (present (member token old :test #'string=)))
      (cond (present
             (cond ((or (eq force :undefined) (not (value-to-boolean force)))
                    (set-token-list tl (remove token old :test #'string=))
                    nil)
                   (t t)))
            ((or (eq force :undefined) (value-to-boolean force))
             (set-token-list tl (append old (list token)))
             t)
            (t nil))))
  (:method "replace" :bool (tl (token :str) (new :str))
    (check-token token)
    (check-token new)
    (let ((old (token-list-tokens tl)))
      (cond ((member token old :test #'string=)
             (set-token-list tl (remove-duplicates (substitute new token old :test #'string=)
                                                   :test #'string= :from-end t))
             t)
            (t nil))))
  (:method "supports" :bool (tl (token :str))
    (let ((supported (token-list-supported tl)))
      (unless supported
        (js-type-error "The token list has no supported tokens"))
      (member (ascii-downcase token) supported :test #'string=))))

;;; ---- DOMStringMap (dataset)

(defun dataset-attribute-name (property)
  "camelCase -> data-camel-case"
  (with-output-to-string (out)
    (write-string "data-" out)
    (loop for c across property
          do (cond ((ascii-upper-p c)
                    (write-char #\- out)
                    (write-char (ascii-downcase-char c) out))
                   (t (write-char c out))))))

(defun dataset-property-name (attribute)
  "data-camel-case -> camelCase; NIL when ATTRIBUTE is not a data attribute."
  (and (string-prefix-p "data-" attribute)
       (notany #'ascii-upper-p attribute)
       (with-output-to-string (out)
         (let ((i 5) (n (length attribute)))
           (loop while (< i n)
                 do (let ((c (char attribute i)))
                      (cond ((and (char= c #\-) (< (1+ i) n)
                                  (ascii-lower-p (char attribute (1+ i))))
                             (write-char (ascii-upcase-char (char attribute (1+ i))) out)
                             (incf i 2))
                            (t (write-char c out) (incf i)))))))))

(definterface "DOMStringMap"
    (:type element
     :override t
     :get (lambda (object key)
            (if (stringp key)
                (let ((v (get-attribute (host-object-data object)
                                        (dataset-attribute-name (lisp-string key)))))
                  (if v (js-string v) :absent))
                :absent))
     :set (lambda (object key value)
            (let ((name (lisp-string (if (integerp key) (format nil "~D" key) key))))
              (when (loop for i from 0 below (1- (length name))
                          thereis (and (char= (char name i) #\-)
                                       (ascii-lower-p (char name (1+ i)))))
                (dom-throw "SyntaxError" "'~A' is not a valid property name" name))
              (set-attribute (host-object-data object) (dataset-attribute-name name)
                             (str value))
              t))
     :delete (lambda (object key)
               (if (stringp key)
                   (progn
                     (remove-attribute (host-object-data object)
                                       (dataset-attribute-name (lisp-string key)))
                     t)
                   :absent))
     :own-keys (lambda (object)
                 (loop for a in (element-attributes (host-object-data object))
                       for name = (dataset-property-name (attr-name a))
                       when name collect name))))
