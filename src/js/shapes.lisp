;;;; Shapes (hidden classes) and the storage of the properties of objects.
;;;;
;;;; The properties with string and symbol keys of an object live in its
;;;; SLOTS; its SHAPE says which key is in which slot, with which attributes.
;;;; Objects that got the same properties in the same order share a shape,
;;;; which is what the inline caches of the compiled code test.  A shape is
;;;; never modified once made, except a dictionary: the private shape of one
;;;; object that has many properties, had one deleted or reconfigured, or is
;;;; used as a prototype.
;;;;
;;;; This file is the raw storage: no accessors are called, no checks made.

(defpackage :clairn/js/shapes
  (:use :cl :clairn/util)
  (:import-from :clairn/js/types #:%make-array #:%make-object #:%make-shape #:*realm* #:*vm*
                #:+attr-accessor+ #:+attr-configurable+ #:+attr-default+ #:+attr-hidden+
                #:+no-slots+ #:copy-shape #:intern-key #:js-array-length #:js-object-p #:key
                #:make-accessor #:make-prop-cell #:obj-elements #:obj-shape #:obj-slots
                #:prop-cell-attrs #:prop-cell-p #:prop-cell-value #:realm-array-shape
                #:realm-object-prototype #:realm-object-shape #:shape #:shape-child-roots
                #:shape-count #:shape-deleted #:shape-dict #:shape-extensible #:shape-info
                #:shape-key #:shape-keys #:shape-lazy #:shape-parent #:shape-proto #:shape-table
                #:shape-transitions #:shape-vtable #:vm #:vm-proto-epoch #:vtable)
  (:export #:%hole #:add-property #:array-dense-p #:array-push #:change-property-attrs
           #:element-keys #:element-own #:element-remove #:element-store #:get-slot-value
           #:grow-slots #:info-attrs #:info-index #:make-array-from-list #:make-array-from-vector
           #:make-array-object #:make-dictionary-shape #:make-closed-root-shape #:make-holes #:make-object #:obj-proto
           #:object-to-dictionary #:put #:put-accessor #:remove-property #:replace-dictionary-shape
           #:root-shape #:set-array-length #:set-object-shape-proto #:shape-extend
           #:shape-find-transition #:shape-key-list #:shape-lookup #:shape-transition))
(in-package :clairn/js/shapes)

(declaim (inline make-info info-index info-attrs))
(defun make-info (index attrs) (logior (ash index 4) attrs))
(defun info-index (info) (ash info -4))
(defun info-attrs (info) (logand info 15))

(defmacro bump-proto-epoch ()
  "The structure of an object used as a prototype changed: the inline
caches of properties found on prototypes must miss."
  `(let ((vm *vm*))
     (setf (vm-proto-epoch vm) (logand (1+ (vm-proto-epoch vm)) #xFFFFFFF))))

(defvar *null-proto-roots* nil "alist vtable -> root shape for objects without prototype")

(defun make-dictionary-shape (proto &key vtable (extensible t))
  (%make-shape :proto proto :dict t :vtable vtable :extensible extensible
               :table (make-hash-table :test 'eq)
               :keys (make-array 8 :initial-element nil)))

;;; ---- lookup

(defstruct (chain-table (:constructor make-chain-table (hash owner)))
  ;; The table of the shapes that are not dictionaries: key -> info of the
  ;; keys of the chain of OWNER, shared by the shapes of that chain (OWNER and
  ;; its ancestors).  On a chain the slot index of a key is its place, so a
  ;; shape has a key of the table when the index is below its count.  (Built
  ;; one property at a time, an object of N properties made a table for each
  ;; shape it went through.)
  hash
  owner)

(defun shape-ancestor-p (ancestor shape)
  "True when ANCESTOR is SHAPE or one of its parents."
  (let ((count (shape-count ancestor)))
    (loop for s = shape then (shape-parent s)
          while (and s (> (shape-count s) count))
          finally (return (eq s ancestor)))))

(defun shape-build-table (shape)
  "Give SHAPE (not a dictionary) a CHAIN-TABLE; returns its hash table."
  (let ((above (loop for s = (shape-parent shape) then (shape-parent s)
                     while s
                     when (shape-table s) return s)))
    (if above
        (let ((table (shape-table above)))
          (cond ((shape-ancestor-p shape (chain-table-owner table))
                 ;; a shape between ABOVE and the owner
                 (setf (shape-table shape) table))
                ((eq (chain-table-owner table) above)
                 ;; extend the table of ABOVE with the keys from SHAPE up to it
                 (let ((hash (chain-table-hash table)))
                   (loop for s = shape then (shape-parent s)
                         until (eq s above)
                         do (setf (gethash (shape-key s) hash) (shape-info s)
                                  (shape-table s) table))
                   (setf (chain-table-owner table) shape)))
                (t (shape-build-new-table shape))))
        (shape-build-new-table shape))
    (chain-table-hash (shape-table shape))))

(defun shape-build-new-table (shape)
  (let ((hash (make-hash-table :test 'eq :size (* 2 (shape-count shape)))))
    (loop for s = shape then (shape-parent s)
          while (shape-parent s)
          do (setf (gethash (shape-key s) hash) (shape-info s)))
    (setf (shape-table shape) (make-chain-table hash shape))))

(declaim (inline shape-chain-lookup))
(defun shape-chain-lookup (shape hash key)
  (let ((info (gethash key hash -1)))
    (declare (fixnum info))
    (if (and (>= info 0) (< (info-index info) (shape-count shape))) info -1)))

(declaim (ftype (function (t t) fixnum) shape-lookup))
(defun shape-lookup (shape key)
  "The info of KEY in SHAPE, or -1."
  (declare (optimize speed))
  (let ((table (shape-table shape)))
    (cond ((null table)
           (if (<= (shape-count shape) 6)
               (loop
                 (when (eq (shape-key shape) key) (return (shape-info shape)))
                 (setf shape (shape-parent shape))
                 (when (null shape) (return -1)))
               (shape-chain-lookup shape (shape-build-table shape) key)))
          ((shape-dict shape) (the fixnum (gethash key table -1)))
          (t (shape-chain-lookup shape (chain-table-hash table) key)))))

(defun shape-key-list (shape)
  (if (shape-dict shape)
      (let ((v (shape-keys shape)) (result '()))
        (declare (simple-vector v))
        (loop for i from (1- (shape-count shape)) downto 0
              do (let ((k (svref v i))) (when k (push k result))))
        result)
      (let ((keys '()))
        (loop for s = shape then (shape-parent s)
              while (shape-parent s)
              do (push (shape-key s) keys))
        keys)))

;;; ---- transitions

(defun shape-find-transition (shape key attrs)
  (let ((tr (shape-transitions shape)))
    (if (hash-table-p tr)
        (dolist (s (gethash key tr) nil)
          (when (= (info-attrs (shape-info s)) attrs) (return s)))
        (dolist (s tr nil)
          (when (and (eq (shape-key s) key) (= (info-attrs (shape-info s)) attrs))
            (return s))))))

(defun shape-add-transition (shape key attrs)
  "A new shape for SHAPE with the property KEY, recorded among the
transitions of SHAPE."
  (let* ((tr (shape-transitions shape))
         (count (shape-count shape))
         (new (%make-shape :proto (shape-proto shape) :parent shape :key key
                           :info (make-info count attrs) :count (1+ count)
                           :lazy (shape-lazy shape)
                           :vtable (shape-vtable shape)
                           :extensible (shape-extensible shape))))
    (cond ((hash-table-p tr) (push new (gethash key tr)))
          ((< (length tr) 8) (push new (shape-transitions shape)))
          (t (let ((table (make-hash-table :test 'eq)))
               (dolist (s tr) (push s (gethash (shape-key s) table)))
               (push new (gethash key table))
               (setf (shape-transitions shape) table))))
    new))

(defun shape-transition (shape key attrs)
  "The shape of an object of SHAPE once it gets the property KEY, or NIL
when the object had better become a dictionary.  The engine's own objects
use SHAPE-EXTEND instead."
  (or (shape-find-transition shape key attrs)
      (let ((tr (shape-transitions shape)))
        (cond ((>= (shape-count shape) 96) nil)
              ((and (hash-table-p tr) (> (hash-table-count tr) 512)) nil)
              (t (shape-add-transition shape key attrs))))))

(defun shape-extend (shape key attrs)
  "Like SHAPE-TRANSITION, but never NIL: for the shapes the engine gives its
own objects (arguments objects, iterator results, functions, regexps), which
must not depend on how many transitions the program gave SHAPE.  The limits
are for the keys of the program; the engine adds only a few known keys, so
it may go past them."
  (or (shape-find-transition shape key attrs)
      (shape-add-transition shape key attrs)))

(defun make-root-shape (proto vtable)
  (let ((s (%make-shape :proto proto :vtable vtable)))
    ;; the root has a parent of NIL and a key of NIL
    s))

(defun make-closed-root-shape (proto)
  "A new root shape of objects that the program cannot extend: only the
engine adds properties to them (private names), and the shapes it goes
to stay not extensible."
  (%make-shape :proto proto :extensible nil))

(defun object-to-dictionary (object)
  "Give OBJECT a shape of its own."
  (let ((shape (obj-shape object)))
    (unless (shape-dict shape)
      (let* ((new (make-dictionary-shape (shape-proto shape) :vtable (shape-vtable shape)
                                                             :extensible (shape-extensible shape)))
             (table (shape-table new))
             (keys (make-array (max 8 (+ (shape-count shape) (ash (shape-count shape) -1)))
                               :initial-element nil))
             (i 0))
        (setf (shape-keys new) keys)
        (setf (shape-lazy new) (shape-lazy shape))
        (dolist (k (shape-key-list shape))
          (setf (svref keys i) k)
          (incf i))
        (loop for s = shape then (shape-parent s)
              while (shape-parent s)
              do (setf (gethash (shape-key s) table) (shape-info s)))
        (setf (shape-count new) (shape-count shape))
        (setf (obj-shape object) new)))
    (obj-shape object)))

(defun replace-dictionary-shape (object)
  "Give the dictionary OBJECT a new shape object (same contents), so that
the inline caches that know the old one miss."
  (let* ((old (obj-shape object))
         (new (copy-shape old)))
    (when (shape-child-roots old)
      (bump-proto-epoch)
      ;; the root shapes of the children stay valid: they name the prototype object
      )
    (setf (obj-shape object) new)))

(defun root-shape (proto &optional vtable)
  "The shape of an object without properties whose prototype is PROTO."
  (if (eq proto :null)
      (or (cdr (assoc vtable *null-proto-roots*))
          (let ((s (make-root-shape :null vtable)))
            (push (cons vtable s) *null-proto-roots*)
            s))
      (let ((ps (object-to-dictionary proto)))
        (or (cdr (assoc vtable (shape-child-roots ps)))
            (let ((s (make-root-shape proto vtable)))
              (push (cons vtable s) (shape-child-roots ps))
              s)))))

;;; ---- objects

(declaim (inline make-plain-object))
(defun make-plain-object (shape)
  (%make-object shape +no-slots+))

(defun make-object (&optional (proto (realm-object-prototype *realm*)))
  "A new ordinary object whose prototype is PROTO (an object or :NULL)."
  (%make-object (if (eq proto (realm-object-prototype *realm*))
                    (realm-object-shape *realm*)
                    (root-shape proto))
                +no-slots+))

(declaim (inline obj-proto))
(defun obj-proto (object) (shape-proto (obj-shape object)))

(defun set-object-shape-proto (object proto)
  "Change the prototype of the ordinary OBJECT, keeping its properties."
  (let ((shape (object-to-dictionary object)))
    (when (shape-child-roots shape) (bump-proto-epoch))
    (let ((new (copy-shape shape)))
      (setf (shape-proto new) proto)
      ;; mark PROTO as a prototype, so that changes to it bump the epoch
      (when (js-object-p proto) (root-shape proto))
      (setf (obj-shape object) new))))

(defun grow-slots (slots needed)
  (declare (simple-vector slots) (fixnum needed))
  (let* ((n (length slots))
         (new (make-array (max needed (if (< n 4) 4 (+ n (ash n -1)))) :initial-element nil)))
    (replace new slots)
    new))

(defun dictionary-compact (object)
  (let* ((old (obj-shape object))
         (new (copy-shape old))
         (old-keys (shape-keys old))
         (old-slots (obj-slots object))
         (old-table (shape-table old))
         (count (- (shape-count old) (shape-deleted old)))
         (keys (make-array (max 8 count) :initial-element nil))
         (table (make-hash-table :test 'eq :size (max 8 (* 2 count))))
         (slots (make-array (max 4 count) :initial-element nil))
         (j 0))
    (dotimes (i (shape-count old))
      (let ((k (svref old-keys i)))
        (when k
          (setf (svref keys j) k)
          (setf (gethash k table) (make-info j (info-attrs (gethash k old-table))))
          (setf (svref slots j) (svref old-slots i))
          (incf j))))
    (setf (shape-keys new) keys (shape-table new) table
          (shape-deleted new) 0 (shape-count new) j)
    (when (shape-child-roots old) (bump-proto-epoch))
    (setf (obj-slots object) slots (obj-shape object) new)))

(defun add-property (object key value attrs)
  "Add the property KEY, which OBJECT does not have.  KEY is not an integer."
  (declare (optimize speed) (fixnum attrs))
  (let* ((shape (obj-shape object))
         (new (if (shape-dict shape) nil (shape-transition shape key attrs))))
    (if new
        (let ((index (shape-count shape))
              (slots (obj-slots object)))
          (declare (fixnum index))
          (when (>= index (length slots))
            (setf slots (grow-slots slots (1+ index)))
            (setf (obj-slots object) slots))
          (setf (svref slots index) value)
          (setf (obj-shape object) new))
        (let* ((shape (object-to-dictionary object))
               (keys (shape-keys shape))
               (index (shape-count shape))
               (slots (obj-slots object)))
          (declare (fixnum index) (simple-vector keys))
          (when (shape-child-roots shape) (bump-proto-epoch))
          (when (>= index (length keys))
            (let ((new (make-array (+ index (ash index -1) 8) :initial-element nil)))
              (replace new keys)
              (setf keys new (shape-keys shape) new)))
          (setf (svref keys index) key)
          (setf (gethash key (shape-table shape)) (make-info index attrs))
          (setf (shape-count shape) (1+ index))
          (when (>= index (length slots))
            (setf slots (grow-slots slots (1+ index)))
            (setf (obj-slots object) slots))
          (setf (svref slots index) value)))
    value))

(defun remove-property (object key)
  "Delete the property KEY (not an integer) that OBJECT has."
  (let* ((shape (object-to-dictionary object))
         (info (gethash key (shape-table shape))))
    (when info
      (when (shape-child-roots shape) (bump-proto-epoch))
      (remhash key (shape-table shape))
      (setf (svref (shape-keys shape) (info-index info)) nil)
      (setf (svref (obj-slots object) (info-index info)) nil)
      (incf (shape-deleted shape))
      (when (and (> (shape-deleted shape) 16)
                 (> (* 2 (shape-deleted shape)) (shape-count shape)))
        (dictionary-compact object)))
    t))

(defun change-property-attrs (object key attrs)
  "Set the attributes of the property KEY (not an integer) that OBJECT has."
  (let* ((shape (object-to-dictionary object))
         (info (gethash key (shape-table shape))))
    (unless (= (info-attrs info) attrs)
      (setf (gethash key (shape-table shape)) (make-info (info-index info) attrs))
      (replace-dictionary-shape object))))

(defun put (object name value &optional (attrs +attr-hidden+))
  "Create or overwrite the property NAME (a string, PKEY or symbol) of
OBJECT without any check.  For setting up built-in objects."
  (let* ((key (if (stringp name) (intern-key name) name))
         (info (shape-lookup (obj-shape object) key)))
    (cond ((< info 0) (add-property object key value attrs))
          (t (unless (= (info-attrs info) attrs) (change-property-attrs object key attrs))
             (setf (svref (obj-slots object) (info-index info)) value)))
    value))

(defun put-accessor (object name getter setter &optional (attrs +attr-configurable+))
  (put object name (make-accessor (or getter :undefined) (or setter :undefined))
       (logior attrs +attr-accessor+)))

(defun get-slot-value (object name)
  "The raw value of the own property NAME, or NIL.  For the engine's own use."
  (let ((info (shape-lookup (obj-shape object) (if (stringp name) (intern-key name) name))))
    (if (< info 0) nil (svref (obj-slots object) (info-index info)))))

;;; ---- elements (the properties with integer keys)

(defconstant +dense-limit+ 64 "an index below this starts a dense vector")

(defun make-holes (n)
  (make-array n :initial-element '%hole))

(defun elements-to-sparse (object)
  (let ((e (obj-elements object)))
    (cond ((hash-table-p e) e)
          (t (let ((table (make-hash-table :test 'eql)))
               (when e
                 (dotimes (i (length e))
                   (let ((v (svref e i)))
                     (unless (eq v '%hole) (setf (gethash i table) v)))))
               (setf (obj-elements object) table))))))

(defun element-own (object index)
  "Two values: the value (or ACCESSOR) and the attributes of the own
element INDEX of OBJECT; the attributes are NIL when there is none."
  (let ((e (obj-elements object)))
    (cond ((null e) (values nil nil))
          ((simple-vector-p e)
           (if (and (typep index 'fixnum) (< index (length e)))
               (let ((v (svref e index)))
                 (if (eq v '%hole) (values nil nil) (values v +attr-default+)))
               (values nil nil)))
          (t (let ((v (gethash index e '%hole)))
               (cond ((eq v '%hole) (values nil nil))
                     ((prop-cell-p v) (values (prop-cell-value v) (prop-cell-attrs v)))
                     (t (values v +attr-default+))))))))

(defun element-store (object index value attrs)
  "Create or overwrite the own element INDEX of OBJECT.  Does not touch the
length of an array."
  (let ((e (obj-elements object)))
    (cond ((/= attrs +attr-default+)
           (setf (gethash index (elements-to-sparse object)) (make-prop-cell value attrs)))
          ((null e)
           (if (and (typep index 'fixnum) (< index +dense-limit+))
               (let ((v (make-holes (max 4 (1+ index)))))
                 (setf (svref v index) value)
                 (setf (obj-elements object) v))
               (setf (gethash index (elements-to-sparse object)) value)))
          ((simple-vector-p e)
           (let ((n (length e)))
             (cond ((not (typep index 'fixnum))
                    (setf (gethash index (elements-to-sparse object)) value))
                   ((< index n) (setf (svref e index) value))
                   ((<= index (+ n (ash n -3) 16)) ; near the end: stay dense
                    (let ((new (make-holes (max (1+ index) (+ n (ash n -1) 4)))))
                      (replace new e)
                      (setf (svref new index) value)
                      (setf (obj-elements object) new)))
                   (t (setf (gethash index (elements-to-sparse object)) value)))))
          (t (setf (gethash index e) value))))
  value)

(defun element-remove (object index)
  (let ((e (obj-elements object)))
    (cond ((null e))
          ((simple-vector-p e)
           (when (and (typep index 'fixnum) (< index (length e)))
             (setf (svref e index) '%hole)))
          (t (remhash index e)))))

(defun element-keys (object)
  "The integer keys of the own elements of OBJECT, ascending."
  (let ((e (obj-elements object)))
    (cond ((null e) '())
          ((simple-vector-p e)
           (let ((keys '()))
             (loop for i from (1- (length e)) downto 0
                   do (unless (eq (svref e i) '%hole) (push i keys)))
             keys))
          (t (sort (hash-keys e) #'<)))))

;;; ---- arrays

(defun make-array-object (&optional (length 0) (elements nil))
  "A new Array of LENGTH whose elements vector (a simple vector, owned by
the array from now on) is ELEMENTS."
  (%make-array (realm-array-shape *realm*) +no-slots+ elements length))

(defun make-array-from-list (list)
  (let* ((n (length list))
         (v (make-array n)))
    (let ((i 0))
      (dolist (x list) (setf (svref v i) x) (incf i)))
    (make-array-object n v)))

(defun make-array-from-vector (vector &optional (start 0) (end (length vector)))
  "A new Array with a copy of VECTOR between START and END."
  (let* ((n (- end start))
         (v (make-array n)))
    (replace v vector :start2 start :end2 end)
    (make-array-object n v)))

(defun array-push (array value)
  "Append VALUE to the Array ARRAY, which must be extensible with a writable length."
  (declare (optimize speed))
  (let ((n (js-array-length array))
        (e (obj-elements array)))
    (if (and (simple-vector-p e) (typep n 'fixnum) (< n (length e)))
        (setf (svref e n) value)
        (element-store array n value +attr-default+))
    (setf (js-array-length array) (1+ n))
    value))

(defun array-dense-p (array)
  "True when the elements of ARRAY from 0 below its length are in a simple
vector without holes (so the vector can be used directly)."
  (let ((e (obj-elements array))
        (n (js-array-length array)))
    (or (eql n 0)
        (and (simple-vector-p e) (typep n 'fixnum) (<= n (length e))
             (not (find '%hole e :end n))))))

(defun set-array-length (array new-length)
  "Truncate or extend ARRAY.  Returns false when an element could not be
deleted (the length is then one more than its index)."
  (let ((old (js-array-length array))
        (e (obj-elements array)))
    (cond ((>= new-length old) (setf (js-array-length array) new-length) t)
          ((null e) (setf (js-array-length array) new-length) t)
          ((simple-vector-p e)
           (let ((n (length e)))
             (when (< new-length n)
               (if (and (> n 64) (< (* 4 new-length) n))
                   (setf (obj-elements array)
                         (if (= new-length 0) nil (subseq e 0 new-length)))
                   (fill e '%hole :start new-length :end (min old n)))))
           (setf (js-array-length array) new-length)
           t)
          (t
           (let ((keys (sort (loop for k being the hash-keys of e
                                   when (>= k new-length) collect k)
                             #'>)))
             (dolist (k keys (progn (setf (js-array-length array) new-length) t))
               (let ((v (gethash k e)))
                 (when (and (prop-cell-p v)
                            (not (logtest (prop-cell-attrs v) +attr-configurable+)))
                   (setf (js-array-length array) (1+ k))
                   (return nil))
                 (remhash k e))))))))
