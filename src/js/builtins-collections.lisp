;;;; Built-ins: Map, Set, WeakMap, WeakSet, WeakRef, FinalizationRegistry.
;;;;
;;;; The data of a Map or a Set is a CTABLE: a doubly linked list of the
;;;; entries in insertion order, plus hash tables from the key to its node.
;;;; The list always ends with an empty node (the sentinel): adding an entry
;;;; fills the sentinel and appends a new one.  A deleted node is unlinked
;;;; and marked, but keeps its NEXT pointer: an iterator standing on it walks
;;;; forward until it finds a node that is not deleted, which is either a live
;;;; entry added before or after, or the sentinel of now.  So iterators stay
;;;; valid whatever happens to the table, without any bookkeeping, and every
;;;; operation is O(1).
;;;;
;;;; Keys compare with SameValueZero.  Four hash tables, made when needed:
;;;;   OBJS  (eql)    objects, symbols, booleans, undefined, null and the
;;;;                  numbers that are integers below 2^53 in magnitude,
;;;;                  as Lisp integers (-0 as 0); every NaN as the marker
;;;;                  %NAN, the infinities as %INF and %-INF
;;;;   STRS  (equal)  strings, by content
;;;;   BIGS  (eql)    BigInts, by their integer
;;;;   DBLS  (eql)    the other numbers: DOUBLE-HASH of the double -> the
;;;;                  list of the nodes with that hash
;;;;
;;;; WeakMap, WeakSet and FinalizationRegistry keep their entries ON THE KEY
;;;; object (a hidden property holding a small table owner -> value), so an
;;;; entry lives exactly as long as its key: see "weak side tables" below.

(defpackage :clairn/js/builtins-collections
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:infinite-p #:nan-p)
  (:import-from :clairn/js/types #:*symbol-iterator* #:*symbol-species* #:*symbol-to-string-tag*
                #:+attr-configurable+ #:+attr-writable+ #:+no-slots+ #:accessor #:finreg-cells
                #:intrinsic #:iterobj-kind #:iterobj-target #:js-array-length #:js-array-p
                #:js-bigint-p #:js-bigint-value #:js-finalization-registry
                #:js-finalization-registry-p #:js-iterator-object-p #:js-map-p #:js-object-p
                #:js-set-p #:js-symbol-p #:js-symbol-registry-key #:js-weakmap #:js-weakmap-p
                #:js-weakref-p #:js-weakset #:js-weakset-p #:key #:make-js-finalization-registry
                #:make-js-iterator-object #:make-js-map #:make-js-set #:make-js-weakmap
                #:make-js-weakref #:make-js-weakset #:map-table #:obj-shape #:obj-slots #:realm
                #:realm-iterator-prototype #:rope-p #:set-table #:weakmap-table #:weakref-target
                #:weakset-table)
  (:import-from :clairn/js/shapes #:add-property #:info-index #:make-array-from-list #:make-object
                #:put #:root-shape #:shape-lookup)
  (:import-from :clairn/js/objects #:call0 #:call1 #:call2 #:call3 #:callable-p #:js-get)
  (:import-from :clairn/js/convert #:display #:flat #:same-value #:to-integer-or-infinity
                #:to-number #:truthy)
  (:import-from :clairn/js/function #:defgetter #:defnative #:get-prototype-from-constructor
                #:make-native-constructor #:native #:throw-range-error #:throw-type-error)
  (:import-from :clairn/js/iteration #:array-iteration-pristine-p #:do-iterator #:iterator-close
                #:iterator-step #:make-iter-result)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/scope #:var)
  (:import-from :clairn/js/compile-class #:make-private-name)
  (:import-from :clairn/js/builtins-object #:group-by))
(in-package :clairn/js/builtins-collections)

;;; ---- the ordered hash table

(defstruct (cnode (:constructor make-cnode (key value)))
  key                                   ; %END in the sentinel, %DELETED once deleted
  value
  (next nil)
  (prev nil))

(defstruct (ctable (:constructor %make-ctable (head tail)))
  (objs nil) (strs nil) (bigs nil) (dbls nil)
  head                                  ; the first node (the sentinel when empty)
  tail                                  ; the sentinel
  (size 0 :type fixnum))

(defun make-ctable ()
  (let ((sentinel (make-cnode '%end nil)))
    (%make-ctable sentinel sentinel)))

(defun double-hash (x)
  "A fixnum hash of the finite double X, computed with arithmetic only (the
EQL hash tables of SBCL are very slow with doubles as keys: its hash of a
double with a short mantissa always ends in the same bits)."
  (declare (double-float x))
  (multiple-value-bind (m e) (decode-float (abs x))
    (declare (double-float m) (fixnum e))
    (let* ((scaled (* m 536870912d0))
           (a (truncate scaled))
           (b (truncate (* (- scaled a) 16777216d0))))
      (declare (fixnum a b))
      (logand (logxor a (ash b 4) (* e 1021) (if (< x 0d0) 5 0)) 536870911))))

(defmacro ctable-hash ((hash k bucket) (table key create) &body body)
  "Evaluate BODY with HASH bound to the hash table of TABLE for KEY (NIL when
there is none and CREATE, a literal, is false), K to the key to use in it
and BUCKET to true when the value in HASH is a list of nodes to search
 (the keys that are doubles)."
  (let ((tb (gensym)) (ky (gensym)))
    (flet ((tbl (accessor test)
             (if create
                 `(or (,accessor ,tb)
                      (setf (,accessor ,tb) (make-hash-table :test ',test)))
                 `(,accessor ,tb))))
      `(let ((,tb ,table) (,ky ,key))
         (multiple-value-bind (,hash ,k ,bucket)
             (cond ((typep ,ky 'fixnum) (values ,(tbl 'ctable-objs 'eql) ,ky nil))
                   ((stringp ,ky) (values ,(tbl 'ctable-strs 'equal) ,ky nil))
                   ((typep ,ky 'double-float)
                    (cond ((nan-p ,ky) (values ,(tbl 'ctable-objs 'eql) '%nan nil))
                          ((infinite-p ,ky)
                           (values ,(tbl 'ctable-objs 'eql) (if (> ,ky 0d0) '%inf '%-inf) nil))
                          ((and (< -9.007199254740992d15 ,ky 9.007199254740992d15)
                                (= ,ky (ffloor ,ky)))
                           ;; an integer (0 for -0): a bignum on clysm above 2^29
                           (values ,(tbl 'ctable-objs 'eql) (truncate ,ky) nil))
                          (t (values ,(tbl 'ctable-dbls 'eql) (double-hash ,ky) t))))
                   ((rope-p ,ky) (values ,(tbl 'ctable-strs 'equal) (flat ,ky) nil))
                   ((js-bigint-p ,ky) (values ,(tbl 'ctable-bigs 'eql) (js-bigint-value ,ky) nil))
                   (t (values ,(tbl 'ctable-objs 'eql) ,ky nil)))
           ,@body)))))

(defun ctable-find (table key)
  "The node of KEY in TABLE, or NIL."
  (declare (optimize speed))
  (ctable-hash (hash k bucket) (table key nil)
    (cond ((null hash) nil)
          (bucket
           (dolist (node (gethash k hash) nil)
             (when (= (the double-float (cnode-key node)) (the double-float key))
               (return node))))
          (t (values (gethash k hash))))))

(declaim (inline canonical-key))
(defun canonical-key (key)
  "CanonicalizeKeyedCollectionKey (and ropes become flat strings)."
  (cond ((and (typep key 'double-float) (= key 0d0)) 0)
        ((rope-p key) (flat key))
        (t key)))

(defun ctable-put (table key value)
  "Set the value of KEY in TABLE, adding the entry at the end when new."
  (declare (optimize speed))
  (ctable-hash (hash k bucket) (table key t)
    (let ((node (if bucket
                    (dolist (node (gethash k hash) nil)
                      (when (= (the double-float (cnode-key node)) (the double-float key))
                        (return node)))
                    (gethash k hash))))
      (if node
          (setf (cnode-value node) value)
          (let ((node (ctable-tail table))
                (sentinel (make-cnode '%end nil)))
            (setf (cnode-key node) (canonical-key key)
                  (cnode-value node) value
                  (cnode-next node) sentinel
                  (cnode-prev sentinel) node
                  (ctable-tail table) sentinel)
            (if bucket
                (push node (gethash k hash))
                (setf (gethash k hash) node))
            (setf (ctable-size table) (1+ (ctable-size table)))))
      value)))

(defun ctable-remove (table key)
  "Delete KEY from TABLE; true when it was there."
  (declare (optimize speed))
  (ctable-hash (hash k bucket) (table key nil)
    (let ((node (cond ((null hash) nil)
                      (bucket
                       (dolist (node (gethash k hash) nil)
                         (when (= (the double-float (cnode-key node)) (the double-float key))
                           (return node))))
                      (t (gethash k hash)))))
      (cond ((null node) nil)
            (t (if bucket
                   (let ((rest (delete node (the list (gethash k hash)) :test #'eq)))
                     (if rest
                         (setf (gethash k hash) rest)
                         (remhash k hash)))
                   (remhash k hash))
               (let ((prev (cnode-prev node))
                     (next (cnode-next node)))
                 (if prev
                     (setf (cnode-next prev) next)
                     (setf (ctable-head table) next))
                 (setf (cnode-prev next) prev)
                 (setf (cnode-key node) '%deleted
                       (cnode-value node) nil
                       (cnode-prev node) nil))
               (setf (ctable-size table) (1- (ctable-size table)))
               t)))))

(defun ctable-clear (table)
  (let ((sentinel (ctable-tail table)))
    (do ((node (ctable-head table) (cnode-next node)))
        ((eq node sentinel))
      (setf (cnode-key node) '%deleted
            (cnode-value node) nil
            (cnode-prev node) nil))
    (setf (ctable-head table) sentinel
          (cnode-prev sentinel) nil
          (ctable-objs table) nil
          (ctable-strs table) nil
          (ctable-bigs table) nil
          (ctable-dbls table) nil
          (ctable-size table) 0)
    nil))

(declaim (inline cnode-live))
(defun cnode-live (node)
  "NODE, or the first node after it that is not deleted.  The result is an
entry, or the sentinel (key %END) at the end."
  (loop
    (if (eq (cnode-key node) '%deleted)
        (setf node (cnode-next node))
        (return node))))

(defmacro do-ctable ((node table) &body body)
  "Evaluate BODY for each entry NODE of TABLE, in order, including the ones
added meanwhile and without the ones deleted meanwhile."
  `(let ((,node (ctable-head ,table)))
     (loop
       (setf ,node (cnode-live ,node))
       (when (eq (cnode-key ,node) '%end) (return nil))
       ,@body
       (setf ,node (cnode-next ,node)))))

(defun ctable-copy (table)
  (let ((new (make-ctable)))
    (do-ctable (node table)
      (ctable-put new (cnode-key node) (cnode-value node)))
    new))

;;; ---- Map and Set objects

(defun make-map-object (&optional (proto (intrinsic :map)))
  (make-js-map :shape (root-shape proto) :slots +no-slots+ :table (make-ctable)))

(defun make-set-object (&optional (proto (intrinsic :set)) (table (make-ctable)))
  (make-js-set :shape (root-shape proto) :slots +no-slots+ :table table))

(defun this-map-table (this name)
  (if (js-map-p this)
      (map-table this)
      (throw-type-error "Method Map.prototype.~A called on incompatible receiver ~A"
                        name (display this))))

(defun this-set-table (this name)
  (if (js-set-p this)
      (set-table this)
      (throw-type-error "Method Set.prototype.~A called on incompatible receiver ~A"
                        name (display this))))

(defun add-entries-from-iterable (target iterable adder pairs fast-adder)
  "AddEntriesFromIterable (PAIRS true) or the loop of the Set constructors.
When ADDER is the function FAST-ADDER and TARGET has a CTABLE, the entries
are stored directly."
  (let ((table (cond ((not (eq adder fast-adder)) nil)
                     ((js-map-p target) (map-table target))
                     ((js-set-p target) (set-table target))
                     (t nil))))
    (flet ((add (item)
             (if pairs
                 (progn
                   (unless (js-object-p item)
                     (throw-type-error "Iterator value ~A is not an entry object" (display item)))
                   (let ((k (js-get item 0))
                         (v (js-get item 1)))
                     (if table
                         (ctable-put table k v)
                         (call2 adder target k v))))
                 (if table
                     (ctable-put table item t)
                     (call1 adder target item)))))
      (if (and (js-array-p iterable) (array-iteration-pristine-p iterable))
          ;; what the array iterator would do
          (let ((i 0))
            (loop
              (when (>= i (js-array-length iterable)) (return))
              (let ((item (js-get iterable i)))
                (incf i)
                (add item))))
          (do-iterator (item iterable)
            (add item)))
      target)))

(defun make-collection-iterator (table kind proto-name)
  (make-js-iterator-object :shape (root-shape (intrinsic proto-name)) :slots +no-slots+
                           :kind kind :target (ctable-head table)))

(defun collection-iterator-next (iterator)
  (let ((node (iterobj-target iterator)))
    (if (null node)
        (make-iter-result :undefined t)
        (let ((node (cnode-live node)))
          (cond ((eq (cnode-key node) '%end)
                 (setf (iterobj-target iterator) nil)
                 (make-iter-result :undefined t))
                (t
                 (setf (iterobj-target iterator) (cnode-next node))
                 (make-iter-result
                  (ecase (iterobj-kind iterator)
                    ((:map-keys :set-values) (cnode-key node))
                    (:map-values (cnode-value node))
                    (:map-entries (make-array-from-list (list (cnode-key node) (cnode-value node))))
                    (:set-entries (make-array-from-list (list (cnode-key node) (cnode-key node)))))
                  nil)))))))

;;; ---- the Set methods of ES2025

(defstruct (set-record (:constructor make-set-record (object size has keys)))
  object size has keys)

(defun get-set-record (object)
  (unless (js-object-p object)
    (throw-type-error "The argument ~A is not a set-like object" (display object)))
  (let ((number (to-number (js-get object (key "size")))))
    (when (nan-p number)
      (throw-type-error "The 'size' property of the argument is not a number"))
    (let ((size (to-integer-or-infinity number)))
      (when (< size 0)
        (throw-range-error "The 'size' property of the argument is negative"))
      (let ((has (js-get object (key "has"))))
        (unless (callable-p has)
          (throw-type-error "The 'has' property of the argument is not a function"))
        (let ((keys (js-get object (key "keys"))))
          (unless (callable-p keys)
            (throw-type-error "The 'keys' property of the argument is not a function"))
          (make-set-record object size has keys))))))

(defun set-record-iterator (record)
  "GetIteratorFromMethod: two values, the iterator and its next method."
  (let ((iterator (call0 (set-record-keys record) (set-record-object record))))
    (unless (js-object-p iterator)
      (throw-type-error "The result of the 'keys' method is not an object"))
    (values iterator (js-get iterator (key "next")))))

(defmacro do-set-record-keys ((var record &optional (iterator (gensym))) &body body)
  "Evaluate BODY for each key of the set-like RECORD.  The iterator is not
closed when BODY throws (it cannot, in these algorithms)."
  (let ((next (gensym)) (done (gensym)))
    `(multiple-value-bind (,iterator ,next) (set-record-iterator ,record)
       (loop
         (multiple-value-bind (,var ,done) (iterator-step ,iterator ,next)
           (when ,done (return nil))
           ,@body)))))

(defun set-record-has-p (record value)
  (truthy (call1 (set-record-has record) (set-record-object record) value)))

;;; ---- weak side tables
;;;
;;; There are no weak references to build on (ANSI CL has none, WebAssembly
;;; GC neither).  A WeakMap that kept its entries in a hash table of its own
;;; would keep every key and value alive as long as the WeakMap lives, which
;;; for the usual long-lived WeakMap (a cache keyed by nodes, the private
;;; data of the instances of a class) means for ever.  So the entries live on
;;; the key instead: the key object gets one hidden property (a private
;;; name, which reflection, proxies and extensibility never see) whose
;;; value is the side table of that object: owner -> value, an alist that
;;; becomes an EQ hash table when it grows.  The entry dies with the key.
;;; What it costs: an entry is not released when the WeakMap dies before
;;; the key (it holds the value and the dead WeakMap until the key dies).
;;; Symbols cannot carry a property: for them the owner keeps an EQ table.

(defvar *weak-side-key* (make-private-name "weak"))

(defconstant +weak-side-alist-limit+ 8)

(declaim (inline can-be-held-weakly))
(defun can-be-held-weakly (value)
  (or (js-object-p value)
      (and (js-symbol-p value) (null (js-symbol-registry-key value)))))

(defun weak-symbol-table (owner create)
  "The table for the symbol keys of OWNER."
  (macrolet ((table (accessor)
               `(or (,accessor owner)
                    (and create (setf (,accessor owner) (make-hash-table :test 'eq))))))
    (etypecase owner
      (js-weakmap (table weakmap-table))
      (js-weakset (table weakset-table))
      (js-finalization-registry (table finreg-cells)))))

(defun weak-get (owner key)
  "Two values: the value of KEY (an object or a symbol) for OWNER, and
whether there is one."
  (declare (optimize speed))
  (if (js-object-p key)
      (let ((info (shape-lookup (obj-shape key) *weak-side-key*)))
        (if (< info 0)
            (values nil nil)
            (let ((side (svref (obj-slots key) (info-index info))))
              (if (listp side)
                  (let ((cell (assoc owner side :test #'eq)))
                    (if cell (values (cdr cell) t) (values nil nil)))
                  (gethash owner side)))))
      (let ((table (weak-symbol-table owner nil)))
        (if table (gethash key table) (values nil nil)))))

(defun weak-put (owner key value)
  (declare (optimize speed))
  (if (js-object-p key)
      (let ((info (shape-lookup (obj-shape key) *weak-side-key*)))
        (if (< info 0)
            (add-property key *weak-side-key* (list (cons owner value)) +attr-writable+)
            (let* ((index (info-index info))
                   (side (svref (obj-slots key) index)))
              (if (listp side)
                  (let ((cell (assoc owner side :test #'eq)))
                    (cond (cell (setf (cdr cell) value))
                          ((< (length (the list side)) +weak-side-alist-limit+)
                           (setf (svref (obj-slots key) index) (acons owner value side)))
                          (t (let ((table (make-hash-table :test 'eq)))
                               (dolist (c side) (setf (gethash (car c) table) (cdr c)))
                               (setf (gethash owner table) value)
                               (setf (svref (obj-slots key) index) table)))))
                  (setf (gethash owner side) value)))))
      (setf (gethash key (weak-symbol-table owner t)) value))
  value)

(defun weak-remove (owner key)
  "True when KEY had a value for OWNER."
  (if (js-object-p key)
      (let ((info (shape-lookup (obj-shape key) *weak-side-key*)))
        (and (>= info 0)
             (let* ((index (info-index info))
                    (side (svref (obj-slots key) index)))
               (if (listp side)
                   (let ((cell (assoc owner side :test #'eq)))
                     (and cell
                          (progn (setf (svref (obj-slots key) index) (remove cell side :test #'eq))
                                 t)))
                   (remhash owner side)))))
      (let ((table (weak-symbol-table owner nil)))
        (and table (remhash key table)))))

;;; ---- the realm

(define-realm-initializer init-collections (realm)
  (let ((iterator-proto (realm-iterator-prototype realm)))
    ;; ================================================================ Map
    (let* ((proto (make-object))
           (set-function nil)
           (ctor (make-native-constructor
                  "Map" 0
                  (native (new-target iterable)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor Map requires 'new'"))
                    (let ((map (make-map-object (get-prototype-from-constructor new-target :map))))
                      (unless (or (eq iterable :undefined) (eq iterable :null))
                        (let ((adder (js-get map (key "set"))))
                          (unless (callable-p adder)
                            (throw-type-error "'~A' returned for property 'set' of object '#<Map>' is not a function"
                                              (display adder)))
                          (add-entries-from-iterable map iterable adder t set-function)))
                      map))
                  proto))
           (iter-proto (make-object iterator-proto)))
      (setf (intrinsic :map realm) proto
            (intrinsic :map-constructor realm) ctor
            (intrinsic :map-iterator-prototype realm) iter-proto)
      (defglobal "Map" ctor)
      (defgetter ctor *symbol-species* (this) this)
      (defnative ctor "groupBy" 2 (this items callback)
        (let* ((map (make-map-object))
               (table (map-table map)))
          (dolist (group (group-by items callback :zero) map)
            (ctable-put table (car group) (make-array-from-list (reverse (cdr group)))))))
      (defnative proto "get" 1 (this key)
        (let ((node (ctable-find (this-map-table this "get") key)))
          (if node (cnode-value node) :undefined)))
      (setf set-function
            (defnative proto "set" 2 (this key value)
              (ctable-put (this-map-table this "set") key value)
              this))
      (defnative proto "has" 1 (this key)
        (and (ctable-find (this-map-table this "has") key) t))
      (defnative proto "delete" 1 (this key)
        (ctable-remove (this-map-table this "delete") key))
      (defnative proto "clear" 0 (this)
        (ctable-clear (this-map-table this "clear"))
        :undefined)
      (defgetter proto "size" (this)
        (ctable-size (this-map-table this "size")))
      (defnative proto "forEach" 1 (this callback this-arg)
        (let ((table (this-map-table this "forEach")))
          (unless (callable-p callback)
            (throw-type-error "~A is not a function" (display callback)))
          (do-ctable (node table)
            (call3 callback this-arg (cnode-value node) (cnode-key node) this))
          :undefined))
      (defnative proto "getOrInsert" 2 (this key value)
        (let* ((table (this-map-table this "getOrInsert"))
               (node (ctable-find table key)))
          (if node
              (cnode-value node)
              (ctable-put table key value))))
      (defnative proto "getOrInsertComputed" 2 (this key callback)
        (let ((table (this-map-table this "getOrInsertComputed")))
          (unless (callable-p callback)
            (throw-type-error "~A is not a function" (display callback)))
          (let* ((key (canonical-key key))
                 (node (ctable-find table key)))
            (if node
                (cnode-value node)
                (ctable-put table key (call1 callback :undefined key))))))
      (defnative proto "keys" 0 (this)
        (make-collection-iterator (this-map-table this "keys") :map-keys :map-iterator-prototype))
      (defnative proto "values" 0 (this)
        (make-collection-iterator (this-map-table this "values") :map-values :map-iterator-prototype))
      (let ((entries (defnative proto "entries" 0 (this)
                       (make-collection-iterator (this-map-table this "entries") :map-entries
                                                 :map-iterator-prototype))))
        (put proto *symbol-iterator* entries))
      (put proto *symbol-to-string-tag* "Map" +attr-configurable+)
      (defnative iter-proto "next" 0 (this)
        (unless (and (js-iterator-object-p this)
                     (member (iterobj-kind this) '(:map-keys :map-values :map-entries)))
          (throw-type-error "next method called on an object that is not a Map Iterator"))
        (collection-iterator-next this))
      (put iter-proto *symbol-to-string-tag* "Map Iterator" +attr-configurable+))

    ;; ================================================================ Set
    (let* ((proto (make-object))
           (add-function nil)
           (ctor (make-native-constructor
                  "Set" 0
                  (native (new-target iterable)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor Set requires 'new'"))
                    (let ((set (make-set-object (get-prototype-from-constructor new-target :set))))
                      (unless (or (eq iterable :undefined) (eq iterable :null))
                        (let ((adder (js-get set (key "add"))))
                          (unless (callable-p adder)
                            (throw-type-error "'~A' returned for property 'add' of object '#<Set>' is not a function"
                                              (display adder)))
                          (add-entries-from-iterable set iterable adder nil add-function)))
                      set))
                  proto))
           (iter-proto (make-object iterator-proto)))
      (setf (intrinsic :set realm) proto
            (intrinsic :set-constructor realm) ctor
            (intrinsic :set-iterator-prototype realm) iter-proto)
      (defglobal "Set" ctor)
      (defgetter ctor *symbol-species* (this) this)
      (setf add-function
            (defnative proto "add" 1 (this value)
              (ctable-put (this-set-table this "add") value t)
              this))
      (defnative proto "has" 1 (this value)
        (and (ctable-find (this-set-table this "has") value) t))
      (defnative proto "delete" 1 (this value)
        (ctable-remove (this-set-table this "delete") value))
      (defnative proto "clear" 0 (this)
        (ctable-clear (this-set-table this "clear"))
        :undefined)
      (defgetter proto "size" (this)
        (ctable-size (this-set-table this "size")))
      (defnative proto "forEach" 1 (this callback this-arg)
        (let ((table (this-set-table this "forEach")))
          (unless (callable-p callback)
            (throw-type-error "~A is not a function" (display callback)))
          (do-ctable (node table)
            (call3 callback this-arg (cnode-key node) (cnode-key node) this))
          :undefined))
      (let ((values (defnative proto "values" 0 (this)
                      (make-collection-iterator (this-set-table this "values") :set-values
                                                :set-iterator-prototype))))
        (put proto "keys" values)
        (put proto *symbol-iterator* values))
      (defnative proto "entries" 0 (this)
        (make-collection-iterator (this-set-table this "entries") :set-entries
                                  :set-iterator-prototype))
      (put proto *symbol-to-string-tag* "Set" +attr-configurable+)
      (defnative iter-proto "next" 0 (this)
        (unless (and (js-iterator-object-p this)
                     (member (iterobj-kind this) '(:set-values :set-entries)))
          (throw-type-error "next method called on an object that is not a Set Iterator"))
        (collection-iterator-next this))
      (put iter-proto *symbol-to-string-tag* "Set Iterator" +attr-configurable+)

      ;; ---- union, intersection ...
      (defnative proto "union" 1 (this other)
        (let ((table (this-set-table this "union"))
              (record (get-set-record other)))
          (multiple-value-bind (iterator next) (set-record-iterator record)
            (let ((result (ctable-copy table)))
              (loop
                (multiple-value-bind (value done) (iterator-step iterator next)
                  (when done (return))
                  (unless (ctable-find result value)
                    (ctable-put result value t))))
              (make-set-object (intrinsic :set) result)))))
      (defnative proto "intersection" 1 (this other)
        (let ((table (this-set-table this "intersection"))
              (record (get-set-record other))
              (result (make-ctable)))
          (if (<= (ctable-size table) (set-record-size record))
              (do-ctable (node table)
                (let ((e (cnode-key node)))
                  (when (set-record-has-p record e)
                    (unless (ctable-find result e)
                      (ctable-put result e t)))))
              (do-set-record-keys (value record)
                (when (and (ctable-find table value)
                           (not (ctable-find result value)))
                  (ctable-put result value t))))
          (make-set-object (intrinsic :set) result)))
      (defnative proto "difference" 1 (this other)
        (let* ((table (this-set-table this "difference"))
               (record (get-set-record other))
               (result (ctable-copy table)))
          (if (<= (ctable-size table) (set-record-size record))
              (do-ctable (node result)
                (let ((e (cnode-key node)))
                  (when (set-record-has-p record e)
                    (ctable-remove result e))))
              (do-set-record-keys (value record)
                (ctable-remove result value)))
          (make-set-object (intrinsic :set) result)))
      (defnative proto "symmetricDifference" 1 (this other)
        (let ((table (this-set-table this "symmetricDifference"))
              (record (get-set-record other)))
          (multiple-value-bind (iterator next) (set-record-iterator record)
            (let ((result (ctable-copy table)))
              (loop
                (multiple-value-bind (value done) (iterator-step iterator next)
                  (when done (return))
                  (if (ctable-find table value)
                      (ctable-remove result value)
                      (unless (ctable-find result value)
                        (ctable-put result value t)))))
              (make-set-object (intrinsic :set) result)))))
      (defnative proto "isSubsetOf" 1 (this other)
        (let ((table (this-set-table this "isSubsetOf"))
              (record (get-set-record other)))
          (and (<= (ctable-size table) (set-record-size record))
               (block scan
                 (do-ctable (node table)
                   (unless (set-record-has-p record (cnode-key node))
                     (return-from scan nil)))
                 t))))
      (defnative proto "isSupersetOf" 1 (this other)
        (let ((table (this-set-table this "isSupersetOf"))
              (record (get-set-record other)))
          (and (>= (ctable-size table) (set-record-size record))
               (block scan
                 (do-set-record-keys (value record iterator)
                   (unless (ctable-find table value)
                     (iterator-close iterator)
                     (return-from scan nil)))
                 t))))
      (defnative proto "isDisjointFrom" 1 (this other)
        (let ((table (this-set-table this "isDisjointFrom"))
              (record (get-set-record other)))
          (block scan
            (if (<= (ctable-size table) (set-record-size record))
                (do-ctable (node table)
                  (when (set-record-has-p record (cnode-key node))
                    (return-from scan nil)))
                (do-set-record-keys (value record iterator)
                  (when (ctable-find table value)
                    (iterator-close iterator)
                    (return-from scan nil))))
            t))))

    ;; ============================================================ WeakMap
    (let* ((proto (make-object))
           (ctor (make-native-constructor
                  "WeakMap" 0
                  (native (new-target iterable)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor WeakMap requires 'new'"))
                    (let ((map (make-js-weakmap
                                :shape (root-shape (get-prototype-from-constructor new-target :weak-map))
                                :slots +no-slots+)))
                      (unless (or (eq iterable :undefined) (eq iterable :null))
                        (let ((adder (js-get map (key "set"))))
                          (unless (callable-p adder)
                            (throw-type-error "'~A' returned for property 'set' of object '#<WeakMap>' is not a function"
                                              (display adder)))
                          (add-entries-from-iterable map iterable adder t nil)))
                      map))
                  proto)))
      (setf (intrinsic :weak-map realm) proto
            (intrinsic :weak-map-constructor realm) ctor)
      (defglobal "WeakMap" ctor)
      (flet ((check (this name)
               (unless (js-weakmap-p this)
                 (throw-type-error "Method WeakMap.prototype.~A called on incompatible receiver ~A"
                                   name (display this)))))
        (defnative proto "get" 1 (this key)
          (check this "get")
          (if (can-be-held-weakly key)
              (multiple-value-bind (value found) (weak-get this key)
                (if found value :undefined))
              :undefined))
        (defnative proto "set" 2 (this key value)
          (check this "set")
          (unless (can-be-held-weakly key)
            (throw-type-error "Invalid value used as weak map key"))
          (weak-put this key value)
          this)
        (defnative proto "has" 1 (this key)
          (check this "has")
          (and (can-be-held-weakly key)
               (nth-value 1 (weak-get this key))
               t))
        (defnative proto "delete" 1 (this key)
          (check this "delete")
          (and (can-be-held-weakly key)
               (weak-remove this key)
               t))
        (defnative proto "getOrInsert" 2 (this key value)
          (check this "getOrInsert")
          (unless (can-be-held-weakly key)
            (throw-type-error "Invalid value used as weak map key"))
          (multiple-value-bind (old found) (weak-get this key)
            (if found old (weak-put this key value))))
        (defnative proto "getOrInsertComputed" 2 (this key callback)
          (check this "getOrInsertComputed")
          (unless (can-be-held-weakly key)
            (throw-type-error "Invalid value used as weak map key"))
          (unless (callable-p callback)
            (throw-type-error "~A is not a function" (display callback)))
          (multiple-value-bind (old found) (weak-get this key)
            (if found old (weak-put this key (call1 callback :undefined key))))))
      (put proto *symbol-to-string-tag* "WeakMap" +attr-configurable+))

    ;; ============================================================ WeakSet
    (let* ((proto (make-object))
           (ctor (make-native-constructor
                  "WeakSet" 0
                  (native (new-target iterable)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor WeakSet requires 'new'"))
                    (let ((set (make-js-weakset
                                :shape (root-shape (get-prototype-from-constructor new-target :weak-set))
                                :slots +no-slots+)))
                      (unless (or (eq iterable :undefined) (eq iterable :null))
                        (let ((adder (js-get set (key "add"))))
                          (unless (callable-p adder)
                            (throw-type-error "'~A' returned for property 'add' of object '#<WeakSet>' is not a function"
                                              (display adder)))
                          (add-entries-from-iterable set iterable adder nil nil)))
                      set))
                  proto)))
      (setf (intrinsic :weak-set realm) proto
            (intrinsic :weak-set-constructor realm) ctor)
      (defglobal "WeakSet" ctor)
      (flet ((check (this name)
               (unless (js-weakset-p this)
                 (throw-type-error "Method WeakSet.prototype.~A called on incompatible receiver ~A"
                                   name (display this)))))
        (defnative proto "add" 1 (this value)
          (check this "add")
          (unless (can-be-held-weakly value)
            (throw-type-error "Invalid value used in weak set"))
          (weak-put this value t)
          this)
        (defnative proto "has" 1 (this value)
          (check this "has")
          (and (can-be-held-weakly value)
               (nth-value 1 (weak-get this value))
               t))
        (defnative proto "delete" 1 (this value)
          (check this "delete")
          (and (can-be-held-weakly value)
               (weak-remove this value)
               t)))
      (put proto *symbol-to-string-tag* "WeakSet" +attr-configurable+))

    ;; ============================================================ WeakRef
    (let* ((proto (make-object))
           (ctor (make-native-constructor
                  "WeakRef" 1
                  (native (new-target target)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor WeakRef requires 'new'"))
                    (unless (can-be-held-weakly target)
                      (throw-type-error "WeakRef: target must be an object or a non-registered symbol"))
                    (make-js-weakref
                     :shape (root-shape (get-prototype-from-constructor new-target :weak-ref))
                     :slots +no-slots+ :target target))
                  proto)))
      (setf (intrinsic :weak-ref realm) proto
            (intrinsic :weak-ref-constructor realm) ctor)
      (defglobal "WeakRef" ctor)
      (defnative proto "deref" 0 (this)
        (unless (js-weakref-p this)
          (throw-type-error "Method WeakRef.prototype.deref called on incompatible receiver ~A"
                            (display this)))
        ;; the target is held strongly: it is never collected
        (weakref-target this))
      (put proto *symbol-to-string-tag* "WeakRef" +attr-configurable+))

    ;; =============================================== FinalizationRegistry
    ;; Nothing is ever collected as far as a script can tell, so the cleanup
    ;; callback is never called and neither the targets nor the held values
    ;; are kept.  Only the unregister tokens are remembered (on the token,
    ;; like a WeakSet), because unregister() tells whether it removed a cell.
    (let* ((proto (make-object))
           (ctor (make-native-constructor
                  "FinalizationRegistry" 1
                  (native (new-target callback)
                    (when (eq new-target :undefined)
                      (throw-type-error "Constructor FinalizationRegistry requires 'new'"))
                    (unless (callable-p callback)
                      (throw-type-error "FinalizationRegistry: cleanup must be callable"))
                    (make-js-finalization-registry
                     :shape (root-shape (get-prototype-from-constructor new-target :finalization-registry))
                     :slots +no-slots+ :callback callback))
                  proto)))
      (setf (intrinsic :finalization-registry realm) proto
            (intrinsic :finalization-registry-constructor realm) ctor)
      (defglobal "FinalizationRegistry" ctor)
      (flet ((check (this name)
               (unless (js-finalization-registry-p this)
                 (throw-type-error "Method FinalizationRegistry.prototype.~A called on incompatible receiver ~A"
                                   name (display this)))))
        (defnative proto "register" 2 (this target held-value token)
          (check this "register")
          (unless (can-be-held-weakly target)
            (throw-type-error "FinalizationRegistry.prototype.register: invalid target"))
          (when (same-value target held-value)
            (throw-type-error "FinalizationRegistry.prototype.register: target and holdings must not be same"))
          (cond ((can-be-held-weakly token) (weak-put this token t))
                ((not (eq token :undefined))
                 (throw-type-error "FinalizationRegistry.prototype.register: invalid unregister token")))
          :undefined)
        (defnative proto "unregister" 1 (this token)
          (check this "unregister")
          (unless (can-be-held-weakly token)
            (throw-type-error "FinalizationRegistry.prototype.unregister: invalid unregister token"))
          (and (weak-remove this token) t)))
      (put proto *symbol-to-string-tag* "FinalizationRegistry" +attr-configurable+))))
