;;;; Built-ins: Array.
;;;;
;;;; Every method is the algorithm of ECMA-262, written with Lisp integers
;;;; for the indices and lengths (an array-like object may be 2^53 - 1
;;;; long).  What makes the plain cases fast:
;;;;
;;;;   - ARR-OWN reads an element straight from the elements vector of an
;;;;     ordinary object when it is there; an own data property needs neither
;;;;     the prototype chain nor [[HasProperty]].  It is evaluated again for
;;;;     every index, so a callback may do anything to the array.
;;;;   - ARR-CREATE writes into the elements vector of a result Array.
;;;;   - the methods that move elements work on the vector directly when
;;;;     ARR-FAST-P holds (see there), checked after all the conversions of
;;;;     the arguments (which can run code).
;;;;   - the loops that ask [[HasProperty]] jump over the absent indices of
;;;;     ordinary objects (ARR-NEXT-PRESENT), so a sparse array of length
;;;;     2^32 - 1 does not cost 2^32 steps.
;;;;
;;;; For the other built-ins: ARRAY-CREATE, ARRAY-SPECIES-CREATE,
;;;; ARRAY-JOIN, STABLE-SORT-VECTOR, ARRAY-SORT-COMPARE-FUNCTION.

(defpackage :clairn/js/builtins-array
  (:use :cl :clairn.util)
  (:import-from :clairn/js/float #:nan-p)
  (:import-from :clairn/js/types #:%make-array #:*realm* #:*symbol-async-iterator*
                #:*symbol-is-concat-spreadable* #:*symbol-iterator* #:*symbol-species*
                #:*symbol-unscopables* #:+attr-configurable+ #:+no-slots+ #:accessor-getter
                #:accessor-p #:fn-realm #:intern-key #:intrinsic #:js-array-length
                #:js-array-length-writable #:js-array-p #:js-object-p #:js-symbol-p #:key
                #:obj-elements #:obj-shape #:pkey-name #:pkey-p #:realm
                #:realm-array-iterator-prototype #:realm-array-prototype #:realm-array-shape
                #:realm-global #:realm-object-prototype #:shape #:shape-extensible #:shape-proto
                #:shape-vtable #:source)
  (:import-from :clairn/js/shapes #:%hole #:array-push #:get-slot-value #:make-holes #:make-object
                #:put #:put-accessor #:root-shape #:shape-key-list)
  (:import-from :clairn/js/objects #:%call #:call0 #:call2 #:call3 #:callable-p #:constructor-p
                #:create-data-property #:create-data-property-or-throw #:get-method
                #:js-delete-or-throw #:js-get #:js-has-property #:js-put #:js-throw #:js-try)
  (:import-from :clairn/js/convert #:display #:get-value #:integer-to-js-string #:is-array
                #:js-strict-equal #:js-string< #:length-of #:norm-int #:relative-index
                #:same-value-zero #:to-integer-or-infinity #:to-number #:to-object #:to-string
                #:to-uint32 #:truthy)
  (:import-from :clairn/js/function #:%a0 #:%a1 #:%a2 #:%a3 #:%argc #:%rest #:&argc #:&args #:&fn
                #:collect-args #:construct-vector #:defnative #:function-realm
                #:get-prototype-from-constructor #:make-js-error-of #:make-native-constructor
                #:make-native-function #:native #:throw-range-error #:throw-type-error
                #:with-call-depth)
  (:import-from :clairn/js/iteration #:get-iterator-from-method #:iterator-close-quietly
                #:iterator-step)
  (:import-from :clairn/js/promise #:new-promise #:promise-resolve-value #:promise-then-native
                #:reject-promise #:resolve-promise)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/compile-resumable #:%failed)
  (:import-from :clairn/js/builtins-object #:object-to-string)
  (:import-from :clairn/js/builtins-iterator #:make-async-from-sync-iterator))
(in-package :clairn/js/builtins-array)

(defconstant +arr-max-length+ 9007199254740991 "2^53 - 1")
(defconstant +arr-max-index+ 4294967295 "2^32 - 1: the first integer that is not an array index")
(defconstant +arr-fast-limit+ 268435456 "the fast paths keep the lengths below this")
(defconstant +arr-string-limit+ 536870000)

;;; ---- elements by Lisp integer

(declaim (inline arr-key))
(defun arr-key (i)
  "The property key of the non-negative Lisp integer I."
  (if (< i +arr-max-index+) i (intern-key (integer-to-js-string i))))

(declaim (inline arr-own))
(defun arr-own (o k)
  "The own element K of the object O when it is a plain data property held
in an elements vector; otherwise %HOLE (which says nothing)."
  (let ((e (obj-elements o)))
    (if (and (simple-vector-p e) (typep k 'fixnum) (< k (length e))
             (null (shape-vtable (obj-shape o))))
        (svref e k)
        '%hole)))

(declaim (inline arr-get))
(defun arr-get (o k)
  "Get(O, K)."
  (let ((v (arr-own o k)))
    (if (eq v '%hole) (js-get o (arr-key k) o) v)))

(defun arr-put (o k value)
  "Set(O, K, VALUE, true)."
  (js-put o (arr-key k) value))

(defun arr-delete (o k)
  "DeletePropertyOrThrow(O, K)."
  (js-delete-or-throw o (arr-key k)))

(defun arr-set-length (o n)
  "Set(O, \"length\", N, true)."
  (js-put o (key "length") (norm-int n)))

(defun arr-create-slow (a k value)
  (create-data-property-or-throw a (arr-key k) value))

(declaim (inline arr-create))
(defun arr-create (a k value)
  "CreateDataPropertyOrThrow(A, K, VALUE)."
  (if (and (js-array-p a) (typep k 'fixnum))
      (let ((shape (obj-shape a))
            (e (obj-elements a))
            (n (js-array-length a)))
        (cond ((shape-vtable shape) (arr-create-slow a k value))
              ((and (simple-vector-p e) (< k (length e)) (< k n)
                    (or (not (eq (svref e k) '%hole)) (shape-extensible shape)))
               (setf (svref e k) value))
              ((and (eql k n) (shape-extensible shape) (js-array-length-writable a)
                    (or (null e) (simple-vector-p e))
                    (< k +arr-fast-limit+))
               (array-push a value))
              (t (arr-create-slow a k value))))
      (arr-create-slow a k value))
  value)

(defun arr-length-overflow ()
  (throw-type-error "Invalid array length: the length would exceed 2^53 - 1"))

(defun arr-check-callable (f)
  (unless (callable-p f)
    (throw-type-error "~A is not a function" (display f))))

;;; ---- the absent indices of ordinary objects

(defun arr-index-of-name (name)
  "The integer that the string NAME is the canonical decimal form of, when
it has 10 to 16 digits; otherwise NIL."
  (let ((n (length name)))
    (and (<= 10 n 16)
         (char/= (char name 0) #\0)
         (let ((value 0))
           (dotimes (i n value)
             (let ((d (- (char-code (char name i)) 48)))
               (if (<= 0 d 9)
                   (setf value (+ (* value 10) d))
                   (return nil))))))))

(defun arr-named-indices (shape)
  "The integers at least 2^32 - 1 that are property names in SHAPE."
  (let ((result '()))
    (dolist (k (shape-key-list shape) result)
      (when (and (pkey-p k) (not (js-symbol-p k)) (stringp (pkey-name k)))
        (let ((n (arr-index-of-name (pkey-name k))))
          (when (and n (>= n +arr-max-index+)) (push n result)))))))

(defun arr-next-present (o i limit)
  "The smallest index J with I <= J < LIMIT that O or one of its prototypes
has as an own property; LIMIT when there is none.  When an object of the
chain is exotic nothing is known and the result is I."
  (let ((best limit) (p o))
    (when (>= i limit) (return-from arr-next-present limit))
    (loop
      (let ((shape (obj-shape p)))
        (when (shape-vtable shape) (return i))
        (let ((e (obj-elements p)))
          (cond ((null e))
                ((simple-vector-p e)
                 (let ((end (if (< best (length e)) best (length e))))
                   (when (< i end)
                     (let ((j i))
                       (declare (fixnum j end))
                       (loop while (< j end)
                             do (if (eq (svref e j) '%hole)
                                    (incf j)
                                    (progn (setf best j) (return))))))))
                (t (maphash (lambda (k v)
                              (declare (ignore v))
                              (when (and (>= k i) (< k best)) (setf best k)))
                            e))))
        (when (> best +arr-max-index+)
          (dolist (n (arr-named-indices shape))
            (when (and (>= n i) (< n best)) (setf best n))))
        (setf p (shape-proto shape))
        (when (eq p :null) (return best))))))

(defun arr-prev-present (o i floor)
  "The largest index J with FLOOR <= J <= I that O or one of its prototypes
has as an own property; FLOOR - 1 when there is none.  When an object of
the chain is exotic the result is I."
  (let ((best (1- floor)) (p o))
    (when (< i floor) (return-from arr-prev-present best))
    (loop
      (let ((shape (obj-shape p)))
        (when (shape-vtable shape) (return i))
        (let ((e (obj-elements p)))
          (cond ((null e))
                ((simple-vector-p e)
                 (let ((j (if (< i (length e)) i (1- (length e)))))
                   (loop while (> j best)
                         do (if (eq (svref e j) '%hole)
                                (decf j)
                                (progn (setf best j) (return))))))
                (t (maphash (lambda (k v)
                              (declare (ignore v))
                              (when (and (<= k i) (> k best)) (setf best k)))
                            e))))
        (when (>= i +arr-max-index+)
          (dolist (n (arr-named-indices shape))
            (when (and (<= n i) (> n best)) (setf best n))))
        (setf p (shape-proto shape))
        (when (eq p :null) (return best))))))

(defmacro arr-do-present ((k v o start end) &body body)
  "Evaluate BODY for each index K from START below END for which
HasProperty(O, K) holds, with V bound to Get(O, K).  The value is NIL
unless BODY leaves with RETURN."
  (let ((oo (gensym "O")) (ee (gensym "END")))
    `(let ((,oo ,o) (,ee ,end) (,k ,start))
       (loop
         (when (>= ,k ,ee) (return nil))
         (let ((,v (arr-own ,oo ,k)))
           (when (and (eq ,v '%hole) (js-has-property ,oo (arr-key ,k)))
             (setf ,v (js-get ,oo (arr-key ,k) ,oo)))
           (cond ((eq ,v '%hole)
                  (let ((next (arr-next-present ,oo (1+ ,k) ,ee)))
                    (setf ,k (if (> next ,k) next (1+ ,k)))))
                 (t ,@body
                    (incf ,k))))))))

(defmacro arr-do-present-down ((k v o start) &body body)
  "Like ARR-DO-PRESENT, from START down to 0."
  (let ((oo (gensym "O")))
    `(let ((,oo ,o) (,k ,start))
       (loop
         (when (< ,k 0) (return nil))
         (let ((,v (arr-own ,oo ,k)))
           (when (and (eq ,v '%hole) (js-has-property ,oo (arr-key ,k)))
             (setf ,v (js-get ,oo (arr-key ,k) ,oo)))
           (cond ((eq ,v '%hole)
                  (let ((prev (arr-prev-present ,oo (1- ,k) 0)))
                    (setf ,k (if (< prev ,k) prev (1- ,k)))))
                 (t ,@body
                    (decf ,k))))))))

;;; ---- plain Arrays

(defun arr-protos-clean-p (realm)
  "True when Array.prototype and Object.prototype of REALM are ordinary,
chained as usual and without elements."
  (let* ((ap (realm-array-prototype realm))
         (op (realm-object-prototype realm))
         (as (obj-shape ap))
         (os (obj-shape op)))
    (flet ((clean (p)
             (let ((e (obj-elements p)))
               (cond ((null e) t)
                     ((simple-vector-p e) (every (lambda (x) (eq x '%hole)) e))
                     (t (zerop (hash-table-count e)))))))
      (and (null (shape-vtable as)) (null (shape-vtable os))
           (eq (shape-proto as) op) (eq (shape-proto os) :null)
           (clean ap) (clean op)))))

(defun arr-plain-p (o)
  "True when O is an ordinary Array of this realm whose elements are in a
vector (or absent) and whose prototypes have no elements: a %HOLE of the
vector, or an index beyond it, is then an absent property that reads as
undefined."
  (and (js-array-p o)
       (let ((shape (obj-shape o))
             (realm *realm*))
         (and (null (shape-vtable shape))
              (eq (shape-proto shape) (realm-array-prototype realm))
              (let ((e (obj-elements o)))
                (or (null e) (simple-vector-p e)))
              (arr-protos-clean-p realm)))))

(defun arr-fast-p (o)
  "ARR-PLAIN-P, and O is extensible with a writable length: its elements
vector may be changed directly (storing %HOLE deletes)."
  (and (arr-plain-p o)
       (shape-extensible (obj-shape o))
       (js-array-length-writable o)))

(defun array-create (length &optional (prealloc t) proto)
  "ArrayCreate: a new Array of LENGTH (a Lisp integer) without elements,
with a RangeError when LENGTH is above 2^32 - 1.  PREALLOC: allocate the
elements vector now.  PROTO defaults to %Array.prototype%."
  (when (> length +arr-max-index+)
    (throw-range-error "Invalid array length"))
  (let ((realm *realm*)
        (elements (if (and prealloc (< 0 length 131073)) (make-holes length) nil)))
    (%make-array (if (or (null proto) (eq proto (realm-array-prototype realm)))
                     (realm-array-shape realm)
                     (root-shape proto))
                 +no-slots+ elements length)))

(defun arr-species-pristine-p (ctor)
  "True when the @@species property of the intrinsic Array constructor CTOR
is the original accessor."
  (let ((a (get-slot-value ctor *symbol-species*)))
    (and (accessor-p a)
         (eq (accessor-getter a) (intrinsic :array-species-getter)))))

(defun array-species-create (original length &optional (prealloc t))
  "ArraySpeciesCreate.  LENGTH is a Lisp integer.  The second value is true
when the result is a new Array made by ArrayCreate, that nobody has seen."
  (if (not (is-array original))
      (values (array-create length prealloc) t)
      (let ((c (js-get original (key "constructor"))))
        (when (and (eq c (intrinsic :array)) (arr-species-pristine-p c))
          (return-from array-species-create (values (array-create length prealloc) t)))
        (when (constructor-p c)
          (let ((realm-c (function-realm c)))
            (when (and (not (eq realm-c *realm*))
                       (eq c (intrinsic :array realm-c)))
              (setf c :undefined))))
        (when (js-object-p c)
          (setf c (js-get c *symbol-species*))
          (when (eq c :null) (setf c :undefined)))
        (cond ((eq c :undefined) (values (array-create length prealloc) t))
              ((not (constructor-p c))
               (throw-type-error "object.constructor[Symbol.species] is not a constructor"))
              (t (values (construct-vector c (vector (norm-int length))) nil))))))

(defun arr-append-raw (a source start end)
  "Append the slots START..END of the vector SOURCE (holes included) to the
unseen plain Array A."
  (declare (simple-vector source))
  (let* ((n (js-array-length a))
         (new (+ n (- end start)))
         (e (obj-elements a)))
    (when (or (null e) (< (length e) new))
      (let ((v (make-holes (if e (max new (+ n (ash n -1) 4)) new))))
        (when e (replace v e :end2 (min n (length e))))
        (setf e v (obj-elements a) v)))
    (replace e source :start1 n :start2 start :end2 end)
    (setf (js-array-length a) new)
    a))

;;; ---- moving elements

(defun arr-raw-move-p (o from to count)
  (and (arr-fast-p o)
       (let ((e (obj-elements o)))
         (and (simple-vector-p e)
              (<= (+ from count) (length e))
              (<= (+ to count) (length e))
              (<= (+ to count) (js-array-length o))))))

(defun arr-move-forward (o from to count)
  "For I from 0 below COUNT: when O has FROM+I, Set(O, TO+I, Get(O, FROM+I)),
otherwise delete TO+I."
  (if (arr-raw-move-p o from to count)
      (let ((e (obj-elements o)))
        (declare (simple-vector e) (fixnum from to count))
        (dotimes (i count)
          (setf (svref e (+ to i)) (svref e (+ from i)))))
      (let ((i 0))
        (loop
          (when (>= i count) (return))
          (let* ((f (+ from i))
                 (v (arr-own o f)))
            (when (and (eq v '%hole) (js-has-property o (arr-key f)))
              (setf v (js-get o (arr-key f) o)))
            (cond ((eq v '%hole)
                   (arr-delete o (+ to i))
                   (let ((p1 (- (arr-next-present o (+ f 1) (+ from count)) from))
                         (p2 (- (arr-next-present o (+ to i 1) (+ to count)) to)))
                     (setf i (max (1+ i) (min p1 p2)))))
                  (t (arr-put o (+ to i) v)
                     (incf i)))))))
  nil)

(defun arr-move-backward (o from to count)
  "Like ARR-MOVE-FORWARD, for I from COUNT - 1 down to 0."
  (if (arr-raw-move-p o from to count)
      (let ((e (obj-elements o)))
        (declare (simple-vector e) (fixnum from to count))
        (loop for i of-type fixnum from (1- count) downto 0
              do (setf (svref e (+ to i)) (svref e (+ from i)))))
      (let ((i (1- count)))
        (loop
          (when (< i 0) (return))
          (let* ((f (+ from i))
                 (v (arr-own o f)))
            (when (and (eq v '%hole) (js-has-property o (arr-key f)))
              (setf v (js-get o (arr-key f) o)))
            (cond ((eq v '%hole)
                   (arr-delete o (+ to i))
                   (let ((p1 (- (arr-prev-present o (- f 1) from) from))
                         (p2 (- (arr-prev-present o (+ to i -1) to) to)))
                     (setf i (min (1- i) (max p1 p2)))))
                  (t (arr-put o (+ to i) v)
                     (decf i)))))))
  nil)

(defun arr-delete-range-down (o from to)
  "DeletePropertyOrThrow(O, K) for K from FROM - 1 down to TO."
  (let ((k (1- from)))
    (loop
      (when (< k to) (return))
      (arr-delete o k)
      (let ((prev (arr-prev-present o (1- k) to)))
        (setf k (if (< prev k) prev (1- k)))))))

;;; ---- join

(defvar *arr-join-stack* '()
  "The objects whose join (or toLocaleString) is running: a cyclic
structure joins as the empty string, as in V8.")

(defun arr-assemble (parts separator total)
  "The string made of PARTS: strings, and integers N standing for N
copies of SEPARATOR."
  (declare (simple-string separator))
  (cond ((= total 0) "")
        ((and (= (length parts) 1) (stringp (aref parts 0))) (aref parts 0))
        (t
         (let ((result (make-string total))
               (pos 0)
               (seplen (length separator)))
           (declare (fixnum pos seplen))
           (dotimes (i (length parts))
             (let ((part (aref parts i)))
               (cond ((stringp part)
                      (replace result (the simple-string part) :start1 pos)
                      (incf pos (length (the simple-string part))))
                     ((= seplen 1)
                      (fill result (schar separator 0) :start pos :end (+ pos part))
                      (incf pos part))
                     (t (dotimes (j part)
                          (replace result separator :start1 pos)
                          (incf pos seplen))))))
           result))))

(defun arr-join-elements (o len separator convert)
  "The elements of O below LEN converted by CONVERT (a function from a
value that is not undefined or null to a simple string, or NIL for the
plain ToString) and joined with the simple string SEPARATOR."
  (declare (simple-string separator))
  (when (or (eql len 0) (member o *arr-join-stack* :test #'eq))
    (return-from arr-join-elements ""))
  (let ((seplen (length separator)))
    (when (>= (* (1- len) seplen) +arr-string-limit+)
      (throw-range-error "Invalid string length"))
    (with-call-depth ()
      (let ((*arr-join-stack* (cons o *arr-join-stack*))
            (parts (make-array 16 :adjustable t :fill-pointer 0))
            (total 0)
            (pending 0)
            (k 0))
        (loop
          (when (>= k len) (return))
          (when (> k 0) (incf pending))
          (let* ((own (arr-own o k))
                 (v (if (eq own '%hole) (js-get o (arr-key k) o) own))
                 (s (cond ((stringp v) v)
                          ((or (eq v :undefined) (eq v :null)) "")
                          (convert (funcall convert v))
                          ((typep v 'fixnum) (integer-to-js-string v))
                          (t (to-string v)))))
            (declare (simple-string s))
            (when (> (length s) 0)
              (when (> pending 0)
                (vector-push-extend pending parts)
                (incf total (* pending seplen))
                (setf pending 0))
              (vector-push-extend s parts)
              (incf total (length s)))
            (when (>= (+ total (* pending seplen)) +arr-string-limit+)
              (throw-range-error "Invalid string length"))
            (if (and (eq own '%hole) (eq v :undefined))
                ;; maybe absent: the absent ones that follow only add separators
                (let ((next (arr-next-present o (1+ k) len)))
                  (when (> next (1+ k)) (incf pending (- next k 1)))
                  (setf k (if (> next k) next (1+ k))))
                (incf k))))
        (when (> pending 0)
          (vector-push-extend pending parts)
          (incf total (* pending seplen)))
        (arr-assemble parts separator total)))))

(defun array-join (o &optional (separator ","))
  "Array.prototype.join for the object O and the simple string SEPARATOR."
  (arr-join-elements o (length-of o) separator nil))

;;; ---- sorting

(defun stable-sort-vector (v n greater)
  "Sort the first N elements of the simple vector V in place, stably.
GREATER is a function of two elements that is true when the first must
come after the second.  It may do anything, including a non-local exit
 (V is then in an unspecified order)."
  (declare (simple-vector v) (fixnum n) (function greater))
  (when (< n 2) (return-from stable-sort-vector v))
  (let ((run 6))
    (declare (fixnum run))
    (loop for lo of-type fixnum from 0 below n by run
          do (let ((hi (min n (+ lo run))))
               (declare (fixnum hi))
               (loop for i of-type fixnum from (1+ lo) below hi
                     do (let ((x (svref v i)) (j i))
                          (declare (fixnum j))
                          (loop while (and (> j lo) (funcall greater (svref v (1- j)) x))
                                do (setf (svref v j) (svref v (1- j)))
                                   (decf j))
                          (setf (svref v j) x)))))
    (when (<= n run) (return-from stable-sort-vector v))
    (let ((src v)
          (dst (make-array n))
          (width run))
      (declare (simple-vector src dst) (fixnum width))
      (loop while (< width n)
            do (loop for lo of-type fixnum from 0 below n by (* 2 width)
                     do (let* ((mid (min n (+ lo width)))
                               (hi (min n (+ lo width width)))
                               (i lo) (j mid) (k lo))
                          (declare (fixnum mid hi i j k))
                          (loop while (and (< i mid) (< j hi))
                                do (if (funcall greater (svref src i) (svref src j))
                                       (progn (setf (svref dst k) (svref src j)) (incf j))
                                       (progn (setf (svref dst k) (svref src i)) (incf i)))
                                   (incf k))
                          (loop while (< i mid)
                                do (setf (svref dst k) (svref src i)) (incf i) (incf k))
                          (loop while (< j hi)
                                do (setf (svref dst k) (svref src j)) (incf j) (incf k))))
               (rotatef src dst)
               (setf width (* 2 width)))
      (unless (eq src v) (replace v src :end2 n))
      v)))

(defun array-sort-compare-function (comparefn)
  "The GREATER function (see STABLE-SORT-VECTOR) of the JavaScript
comparison function COMPAREFN for values that are not undefined."
  (lambda (a b)
    (let ((r (call2 comparefn :undefined a b)))
      (if (typep r 'fixnum)
          (> r 0)
          (let ((n (to-number r)))
            (cond ((typep n 'fixnum) (> n 0))
                  ((nan-p n) nil)
                  (t (> n 0d0))))))))

(defun arr-sort-values (v n comparefn)
  "SortCompare applied to the first N elements of the simple vector V."
  (declare (simple-vector v) (fixnum n))
  ;; undefined sorts last
  (let ((m 0))
    (declare (fixnum m))
    (dotimes (i n)
      (let ((x (svref v i)))
        (unless (eq x :undefined)
          (setf (svref v m) x)
          (incf m))))
    (fill v :undefined :start m :end n)
    (cond ((not (eq comparefn :undefined))
           (stable-sort-vector v m (array-sort-compare-function comparefn)))
          ((dotimes (i m t) (unless (typep (svref v i) 'fixnum) (return nil)))
           ;; small integers: compare their decimal strings without making them all
           (let ((strings (make-array m)))
             (dotimes (i m)
               (setf (svref strings i) (cons (integer-to-js-string (svref v i)) (svref v i))))
             (stable-sort-vector strings m
                                 (lambda (a b) (js-string< (car b) (car a))))
             (dotimes (i m) (setf (svref v i) (cdr (svref strings i))))))
          (t
           (let ((pairs (make-array m)))
             (dotimes (i m)
               (setf (svref pairs i) (cons (to-string (svref v i)) (svref v i))))
             (stable-sort-vector pairs m
                                 (lambda (a b) (js-string< (car b) (car a))))
             (dotimes (i m) (setf (svref v i) (cdr (svref pairs i)))))))
    v))

(defun arr-collect (o len skip-holes)
  "The values of O below LEN as a simple vector and their number; with
SKIP-HOLES only those of the indices that O has."
  (cond ((and (arr-plain-p o) (obj-elements o)
              (eql len (js-array-length o))
              (<= len (length (obj-elements o))))
         (let ((v (subseq (obj-elements o) 0 len))
               (n len))
           (if skip-holes
               (let ((m 0))
                 (dotimes (i len)
                   (let ((x (svref v i)))
                     (unless (eq x '%hole) (setf (svref v m) x) (incf m))))
                 (setf n m))
               (dotimes (i len)
                 (when (eq (svref v i) '%hole) (setf (svref v i) :undefined))))
           (values v n)))
        (skip-holes
         (let ((out (make-array 16 :adjustable t :fill-pointer 0)))
           (arr-do-present (k v o 0 len)
             (vector-push-extend v out))
           (values (coerce out 'simple-vector) (length out))))
        (t
         (when (> len +arr-fast-limit+)
           (throw-range-error "Invalid array length"))
         (let ((v (make-array len)))
           (dotimes (k len)
             (setf (svref v k) (arr-get o k)))
           (values v len)))))

;;; ---- the pieces shared by several methods

(defun arr-relative-index (value len)
  "The index that an argument like the start of slice means."
  (relative-index value len 0))

(defun arr-flatten-into (target source source-len start depth mapper this-arg)
  "FlattenIntoArray: the next index of TARGET."
  (let ((target-index start))
    (arr-do-present (i v source 0 source-len)
      (let ((element (if mapper (call3 mapper this-arg v (norm-int i) source) v)))
        (if (and (> depth 0) (is-array element))
            (setf target-index
                  (with-call-depth ()
                    (arr-flatten-into target element (length-of element) target-index
                                      (1- depth) nil nil)))
            (progn
              (when (>= target-index +arr-max-length+) (arr-length-overflow))
              (arr-create target target-index element)
              (incf target-index)))))
    target-index))

(defun arr-concat-spreadable-p (e)
  "IsConcatSpreadable."
  (and (js-object-p e)
       (let ((s (js-get e *symbol-is-concat-spreadable*)))
         (if (eq s :undefined)
             (is-array e)
             (truthy s)))))

(defun arr-concat (o items)
  "Array.prototype.concat of O and the simple vector ITEMS."
  (declare (simple-vector items))
  (multiple-value-bind (a fresh) (array-species-create o 0)
    (let ((n 0))
      (loop for index from -1 below (length items)
            do (let ((e (if (< index 0) o (svref items index))))
                 (cond
                   ((arr-concat-spreadable-p e)
                    (let ((len (length-of e)))
                      (when (> (+ n len) +arr-max-length+) (arr-length-overflow))
                      (cond
                        ((and fresh
                              (< (+ n len) +arr-fast-limit+)
                              (eql (js-array-length a) n)
                              (arr-plain-p e)
                              (obj-elements e)
                              (<= len (length (obj-elements e)))
                              (let ((ae (obj-elements a)))
                                (or (null ae) (and (simple-vector-p ae) (<= n (length ae))))))
                         (arr-append-raw a (obj-elements e) 0 len)
                         (incf n len))
                        (t
                         (let ((base n))
                           (arr-do-present (k v e 0 len)
                             (arr-create a (+ base k) v))
                           (incf n len))))))
                   (t
                    (when (>= n +arr-max-length+) (arr-length-overflow))
                    (arr-create a n e)
                    (incf n)))))
      (arr-set-length a n)
      a)))

(defun arr-from-iterable (c items using mapfn this-arg)
  "The iterator half of Array.from."
  (let* ((realm *realm*)
         (mapping (not (eq mapfn :undefined)))
         (plain-ctor (or (eq c (intrinsic :array realm)) (not (constructor-p c))))
         (a (if plain-ctor (array-create 0) (construct-vector c (vector)))))
    (cond
      ((and (js-array-p items)
            (null (shape-vtable (obj-shape items)))
            (eq using (intrinsic :array-values realm))
            (eq (get-slot-value (realm-array-iterator-prototype realm) (key "next"))
                (intrinsic :array-iterator-next realm)))
       ;; what the Array iterator would do, without the iterator
       (cond
         ((and plain-ctor (not mapping) (arr-plain-p items) (obj-elements items)
               (<= (js-array-length items) (length (obj-elements items))))
          (let* ((n (js-array-length items))
                 (v (subseq (obj-elements items) 0 n)))
            (dotimes (i n)
              (when (eq (svref v i) '%hole) (setf (svref v i) :undefined)))
            (setf (obj-elements a) v
                  (js-array-length a) n)
            a))
         (t
          (let ((k 0))
            (loop
              (when (>= k (js-array-length items)) (return))
              (let ((v (arr-get items k)))
                (arr-create a k (if mapping (call2 mapfn this-arg v (norm-int k)) v)))
              (incf k))
            (arr-set-length a k)
            a))))
      (t
       (multiple-value-bind (iterator next) (get-iterator-from-method items using)
         (let ((k 0))
           (loop
             (when (>= k +arr-max-length+)
               (iterator-close-quietly iterator)
               (arr-length-overflow))
             (multiple-value-bind (value done) (iterator-step iterator next)
               (when done
                 (arr-set-length a k)
                 (return a))
               (js-try (progn
                         (arr-create a k (if mapping
                                             (call2 mapfn this-arg value (norm-int k))
                                             value))
                         nil)
                       (e)
                       (progn (iterator-close-quietly iterator)
                              (js-throw e))))
             (incf k))))))))

(defun arr-from-array-like (c items mapfn this-arg)
  "The array-like half of Array.from."
  (let* ((mapping (not (eq mapfn :undefined)))
         (array-like (to-object items))
         (len (length-of array-like))
         (a (if (constructor-p c)
                (construct-vector c (vector (norm-int len)))
                (array-create len))))
    (dotimes (k len)
      (let ((v (arr-get array-like k)))
        (arr-create a k (if mapping (call2 mapfn this-arg v (norm-int k)) v))))
    (arr-set-length a len)
    a))

;;; ---- Array.fromAsync
;;;
;;; The async function of the specification, written with continuations:
;;; ARR-AWAIT is Await.

(defun arr-await (value promise on-fulfilled &optional on-rejected)
  "Call ON-FULFILLED later with the awaited VALUE.  A rejection goes to
ON-REJECTED (default: it rejects PROMISE); what the continuations throw
rejects PROMISE."
  (let* ((reject (or on-rejected (lambda (e) (reject-promise promise e))))
         (p (js-try (promise-resolve-value value)
                    (e)
                    (progn (funcall reject e)
                           (return-from arr-await nil)))))
    (promise-then-native
     p
     (lambda (v) (js-try (funcall on-fulfilled v) (e) (reject-promise promise e)))
     (lambda (e) (js-try (funcall reject e) (e2) (reject-promise promise e2))))
    nil))

(defun arr-async-close (iterator error promise)
  "AsyncIteratorClose for the throw completion ERROR, then reject PROMISE."
  (flet ((finish () (reject-promise promise error) nil))
    (let ((method (js-try (get-method iterator (key "return"))
                          (e) (declare (ignore e)) '%failed)))
      (if (or (eq method '%failed) (eq method :undefined))
          (finish)
          (let ((inner (js-try (call0 method iterator) (e) (declare (ignore e)) '%failed)))
            (if (eq inner '%failed)
                (finish)
                (let ((p (js-try (promise-resolve-value inner)
                                 (e) (declare (ignore e)) '%failed)))
                  (if (eq p '%failed)
                      (finish)
                      (promise-then-native p
                                           (lambda (v) (declare (ignore v)) (finish))
                                           (lambda (e) (declare (ignore e)) (finish)))))))))))

(defun arr-from-async-iterator (c iterator next mapfn this-arg promise)
  (let ((mapping (not (eq mapfn :undefined)))
        (a (if (constructor-p c) (construct-vector c (vector)) (array-create 0)))
        (k 0))
    (labels ((fail (e) (arr-async-close iterator e promise))
             (store (v)
               (js-try (arr-create a k v)
                       (e)
                       (progn (fail e)
                              (return-from store nil)))
               (incf k)
               (next-step))
             (handle (result)
               (unless (js-object-p result)
                 (throw-type-error "Iterator result ~A is not an object" (display result)))
               (cond ((truthy (js-get result (key "done")))
                      (arr-set-length a k)
                      (resolve-promise promise a))
                     (t
                      (let ((value (js-get result (key "value"))))
                        (if mapping
                            (let ((mapped (js-try (call2 mapfn this-arg value (norm-int k))
                                                  (e)
                                                  (progn (fail e)
                                                         (return-from handle nil)))))
                              (arr-await mapped promise #'store #'fail))
                            (store value))))))
             (next-step ()
               (if (>= k +arr-max-length+)
                   (fail (make-js-error-of :type-error "Invalid array length"))
                   (arr-await (call0 next iterator) promise #'handle))))
      (next-step))))

(defun arr-from-async-array-like (c items mapfn this-arg promise)
  (let* ((mapping (not (eq mapfn :undefined)))
         (array-like (to-object items))
         (len (length-of array-like))
         (a (if (constructor-p c)
                (construct-vector c (vector (norm-int len)))
                (array-create len)))
         (k 0))
    (labels ((store (v)
               (arr-create a k v)
               (incf k)
               (next-step))
             (next-step ()
               (cond ((>= k len)
                      (arr-set-length a len)
                      (resolve-promise promise a))
                     (t
                      (arr-await (arr-get array-like k) promise
                                 (lambda (v)
                                   (if mapping
                                       (arr-await (call2 mapfn this-arg v (norm-int k))
                                                  promise #'store)
                                       (store v))))))))
      (next-step))))

(defun arr-from-async (c items mapfn this-arg)
  "Array.fromAsync."
  (let ((promise (new-promise)))
    (js-try
     (progn
       (unless (eq mapfn :undefined) (arr-check-callable mapfn))
       (let* ((using-async (get-method items *symbol-async-iterator*))
              (using-sync (if (eq using-async :undefined)
                              (get-method items *symbol-iterator*)
                              :undefined)))
         (cond ((not (eq using-async :undefined))
                (multiple-value-bind (iterator next)
                    (get-iterator-from-method items using-async)
                  (arr-from-async-iterator c iterator next mapfn this-arg promise)))
               ((not (eq using-sync :undefined))
                (multiple-value-bind (iterator next)
                    (get-iterator-from-method items using-sync)
                  (let ((wrapped (make-async-from-sync-iterator iterator next)))
                    (arr-from-async-iterator c wrapped (js-get wrapped (key "next"))
                                             mapfn this-arg promise))))
               (t (arr-from-async-array-like c items mapfn this-arg promise)))))
     (e) (reject-promise promise e))
    promise))

(defun arr-construct (fn new-target argc a0 args)
  "The Array constructor.  ARGS is a fresh vector of the arguments when
there are at least two."
  (let* ((realm (or (fn-realm fn) *realm*))
         (proto (if (or (eq new-target :undefined) (eq new-target fn))
                    (realm-array-prototype realm)
                    (get-prototype-from-constructor new-target :array)))
         (shape (if (eq proto (realm-array-prototype realm))
                    (realm-array-shape realm)
                    (root-shape proto))))
    (cond ((= argc 0) (%make-array shape +no-slots+ nil 0))
          ((= argc 1)
           (if (numberp a0)
               (let ((n (to-uint32 a0)))
                 (unless (= n a0) (throw-range-error "Invalid array length"))
                 (%make-array shape +no-slots+
                              (if (< 0 n 131073) (make-holes n) nil)
                              n))
               (%make-array shape +no-slots+ (vector a0) 1)))
          (t (%make-array shape +no-slots+ args argc)))))

;;; ---- the realm

(define-realm-initializer init-array (realm)
  (let* ((proto (realm-array-prototype realm))
         (ctor (make-native-constructor
                "Array" 1
                (native (new-target a0 &argc argc &fn fn)
                  (arr-construct fn new-target argc a0
                                 (if (> argc 1)
                                     (collect-args %argc %a0 %a1 %a2 %a3 %rest)
                                     nil)))
                proto)))
    (setf (intrinsic :array realm) ctor)
    (defglobal "Array" ctor)

    ;; ---- Array
    (defnative ctor "isArray" 1 (this value) (is-array value))
    (defnative ctor "of" 0 (this &args args)
      (let* ((len (length args))
             (a (if (constructor-p this)
                    (construct-vector this (vector len))
                    (array-create len))))
        (dotimes (k len)
          (arr-create a k (svref args k)))
        (arr-set-length a len)
        a))
    (defnative ctor "from" 1 (this items mapfn this-arg)
      (unless (eq mapfn :undefined) (arr-check-callable mapfn))
      (let ((using (get-method items *symbol-iterator*)))
        (if (eq using :undefined)
            (arr-from-array-like this items mapfn this-arg)
            (arr-from-iterable this items using mapfn this-arg))))
    (defnative ctor "fromAsync" 1 (this items mapfn this-arg)
      (arr-from-async this items mapfn this-arg))
    (setf (intrinsic :array-species-getter realm)
          (make-native-function "get [Symbol.species]" 0 (native (this) this)))
    (put-accessor ctor *symbol-species* (intrinsic :array-species-getter realm) nil)

    ;; ---- Array.prototype: reading
    (defnative proto "at" 1 (this index)
      (let* ((o (to-object this))
             (len (length-of o))
             (rel (to-integer-or-infinity index)))
        (if (not (integerp rel))
            :undefined
            (let ((k (if (>= rel 0) rel (+ len rel))))
              (if (or (< k 0) (>= k len))
                  :undefined
                  (arr-get o k))))))

    (defnative proto "concat" 1 (this &args args)
      (arr-concat (to-object this) args))

    (defnative proto "includes" 1 (this search from)
      (let* ((o (to-object this))
             (len (length-of o)))
        (if (eql len 0)
            nil
            (let ((n (to-integer-or-infinity from)))
              (block nil
                (unless (integerp n)
                  (if (> n 0d0) (return nil) (setf n 0)))
                (let ((k (if (>= n 0) n (max (+ len n) 0))))
                  (loop
                    (when (>= k len) (return nil))
                    (let ((v (arr-own o k)))
                      (cond ((not (eq v '%hole))
                             (when (or (eq v search) (same-value-zero search v)) (return t))
                             (incf k))
                            (t
                             (setf v (js-get o (arr-key k) o))
                             (when (same-value-zero search v) (return t))
                             (if (eq v :undefined)
                                 (let ((next (arr-next-present o (1+ k) len)))
                                   (setf k (if (> next k) next (1+ k))))
                                 (incf k))))))))))))

    (defnative proto "indexOf" 1 (this search from)
      (let* ((o (to-object this))
             (len (length-of o)))
        (if (eql len 0)
            -1
            (let ((n (to-integer-or-infinity from)))
              (block nil
                (unless (integerp n)
                  (if (> n 0d0) (return -1) (setf n 0)))
                (or (arr-do-present (k v o (if (>= n 0) n (max (+ len n) 0)) len)
                      (when (or (and (eq v search) (not (floatp v)))
                                (js-strict-equal search v))
                        (return (norm-int k))))
                    -1))))))

    (defnative proto "lastIndexOf" 1 (this search from &argc argc)
      (let* ((o (to-object this))
             (len (length-of o)))
        (if (eql len 0)
            -1
            (let ((n (if (> argc 1) (to-integer-or-infinity from) (1- len))))
              (block nil
                (unless (integerp n)
                  (if (> n 0d0) (setf n (1- len)) (return -1)))
                (or (arr-do-present-down (k v o (if (>= n 0) (min n (1- len)) (+ len n)))
                      (when (or (and (eq v search) (not (floatp v)))
                                (js-strict-equal search v))
                        (return (norm-int k))))
                    -1))))))

    (let ((join (defnative proto "join" 1 (this separator)
                  (let* ((o (to-object this))
                         (len (length-of o))
                         (sep (if (eq separator :undefined) "," (to-string separator))))
                    (arr-join-elements o len sep nil)))))
      (setf (intrinsic :array-join realm) join)
      (setf (intrinsic :array-to-string realm)
            (defnative proto "toString" 0 (this)
              (let* ((array (to-object this))
                     (f (js-get array (key "join"))))
                (cond ((eq f join) (arr-join-elements array (length-of array) "," nil))
                      ((callable-p f) (call0 f array))
                      (t (object-to-string array)))))))

    (defnative proto "toLocaleString" 0 (this locales options)
      ;; ECMA-402 passes the arguments on; ECMA-262 alone passes none
      (let* ((o (to-object this))
             (len (length-of o))
             (intl (js-object-p (get-slot-value (realm-global *realm*) (key "Intl")))))
        (arr-join-elements o len ","
                           (lambda (v)
                             (let ((f (get-value v (key "toLocaleString"))))
                               (to-string (if intl
                                              (call2 f v locales options)
                                              (call0 f v))))))))

    (defnative proto "slice" 2 (this start end)
      (let* ((o (to-object this))
             (len (length-of o))
             (k (arr-relative-index start len))
             (final (relative-index end len len))
             (count (max (- final k) 0)))
        (multiple-value-bind (a fresh) (array-species-create o count nil)
          (cond
            ((and fresh (> count 0) (< count +arr-fast-limit+)
                  (arr-plain-p o) (obj-elements o)
                  (<= final (length (obj-elements o))))
             ;; the holes stay holes; the length is set as the generic path does
             (setf (obj-elements a) (subseq (obj-elements o) k final))
             a)
            (t
             (let ((start k))
               (arr-do-present (i v o start final)
                 (arr-create a (- i start) v))
               (arr-set-length a count)
               a))))))

    ;; ---- Array.prototype: callbacks
    (defnative proto "forEach" 1 (this callback this-arg)
      (let* ((o (to-object this))
             (len (length-of o)))
        (arr-check-callable callback)
        (arr-do-present (k v o 0 len)
          (call3 callback this-arg v (norm-int k) o))
        :undefined))

    (defnative proto "map" 1 (this callback this-arg)
      (let* ((o (to-object this))
             (len (length-of o)))
        (arr-check-callable callback)
        (let ((a (array-species-create o len)))
          (arr-do-present (k v o 0 len)
            (arr-create a k (call3 callback this-arg v (norm-int k) o)))
          a)))

    (defnative proto "filter" 1 (this callback this-arg)
      (let* ((o (to-object this))
             (len (length-of o)))
        (arr-check-callable callback)
        (let ((a (array-species-create o 0))
              (to 0))
          (arr-do-present (k v o 0 len)
            (when (truthy (call3 callback this-arg v (norm-int k) o))
              (arr-create a to v)
              (incf to)))
          a)))

    (defnative proto "some" 1 (this callback this-arg)
      (let* ((o (to-object this))
             (len (length-of o)))
        (arr-check-callable callback)
        (arr-do-present (k v o 0 len)
          (when (truthy (call3 callback this-arg v (norm-int k) o))
            (return t)))))

    (defnative proto "every" 1 (this callback this-arg)
      (let* ((o (to-object this))
             (len (length-of o)))
        (arr-check-callable callback)
        (not (arr-do-present (k v o 0 len)
               (unless (truthy (call3 callback this-arg v (norm-int k) o))
                 (return t))))))

    (flet ((find-forward (this predicate this-arg want-index)
             (let* ((o (to-object this))
                    (len (length-of o)))
               (arr-check-callable predicate)
               (let ((k 0))
                 (loop
                   (when (>= k len) (return (if want-index -1 :undefined)))
                   (let ((v (arr-get o k)))
                     (when (truthy (call3 predicate this-arg v (norm-int k) o))
                       (return (if want-index (norm-int k) v))))
                   (incf k)))))
           (find-backward (this predicate this-arg want-index)
             (let* ((o (to-object this))
                    (len (length-of o)))
               (arr-check-callable predicate)
               (let ((k (1- len)))
                 (loop
                   (when (< k 0) (return (if want-index -1 :undefined)))
                   (let ((v (arr-get o k)))
                     (when (truthy (call3 predicate this-arg v (norm-int k) o))
                       (return (if want-index (norm-int k) v))))
                   (decf k))))))
      (defnative proto "find" 1 (this predicate this-arg)
        (find-forward this predicate this-arg nil))
      (defnative proto "findIndex" 1 (this predicate this-arg)
        (find-forward this predicate this-arg t))
      (defnative proto "findLast" 1 (this predicate this-arg)
        (find-backward this predicate this-arg nil))
      (defnative proto "findLastIndex" 1 (this predicate this-arg)
        (find-backward this predicate this-arg t)))

    (defnative proto "reduce" 1 (this callback initial &argc argc)
      (let* ((o (to-object this))
             (len (length-of o))
             (k 0)
             (acc initial))
        (arr-check-callable callback)
        (when (< argc 2)
          (let ((found nil))
            (arr-do-present (i v o 0 len)
              (setf acc v found t k (1+ i))
              (return))
            (unless found
              (throw-type-error "Reduce of empty array with no initial value"))))
        (arr-do-present (i v o k len)
          (setf acc (%call callback :undefined 4 acc v (norm-int i) o)))
        acc))

    (defnative proto "reduceRight" 1 (this callback initial &argc argc)
      (let* ((o (to-object this))
             (len (length-of o))
             (k (1- len))
             (acc initial))
        (arr-check-callable callback)
        (when (< argc 2)
          (let ((found nil))
            (arr-do-present-down (i v o k)
              (setf acc v found t k (1- i))
              (return))
            (unless found
              (throw-type-error "Reduce of empty array with no initial value"))))
        (arr-do-present-down (i v o k)
          (setf acc (%call callback :undefined 4 acc v (norm-int i) o)))
        acc))

    (defnative proto "flat" 0 (this depth)
      (let* ((o (to-object this))
             (len (length-of o))
             (depth-num (if (eq depth :undefined)
                            1
                            (let ((d (to-integer-or-infinity depth)))
                              (cond ((not (integerp d)) (if (> d 0d0) +arr-max-length+ 0))
                                    ((< d 0) 0)
                                    (t d)))))
             (a (array-species-create o 0)))
        (arr-flatten-into a o len 0 depth-num nil nil)
        a))

    (defnative proto "flatMap" 1 (this mapper this-arg)
      (let* ((o (to-object this))
             (len (length-of o)))
        (arr-check-callable mapper)
        (let ((a (array-species-create o 0)))
          (arr-flatten-into a o len 0 1 mapper this-arg)
          a)))

    ;; ---- Array.prototype: changing the array
    (defnative proto "push" 1 (this a0 &argc argc)
      (let ((o (to-object this)))
        (cond
          ((and (arr-fast-p o) (< (+ (js-array-length o) argc) +arr-fast-limit+))
           (cond ((= argc 1) (array-push o a0))
                 ((> argc 1)
                  (let ((args (collect-args %argc %a0 %a1 %a2 %a3 %rest)))
                    (dotimes (i argc) (array-push o (svref args i))))))
           (js-array-length o))
          (t
           (let ((len (length-of o))
                 (args (collect-args %argc %a0 %a1 %a2 %a3 %rest)))
             (when (> (+ len argc) +arr-max-length+) (arr-length-overflow))
             (dotimes (i argc)
               (arr-put o (+ len i) (svref args i)))
             (arr-set-length o (+ len argc))
             (norm-int (+ len argc)))))))

    (defnative proto "pop" 0 (this)
      (let ((o (to-object this)))
        (cond
          ((and (arr-fast-p o) (> (js-array-length o) 0))
           (let ((n (1- (js-array-length o)))
                 (e (obj-elements o))
                 (v '%hole))
             (when (and e (< n (length e)))
               (setf v (svref e n))
               (setf (svref e n) '%hole))
             (setf (js-array-length o) n)
             (if (eq v '%hole) :undefined v)))
          (t
           (let ((len (length-of o)))
             (cond ((eql len 0)
                    (arr-set-length o 0)
                    :undefined)
                   (t
                    (let* ((new-len (1- len))
                           (element (arr-get o new-len)))
                      (arr-delete o new-len)
                      (arr-set-length o new-len)
                      element))))))))

    (defnative proto "shift" 0 (this)
      (let* ((o (to-object this))
             (len (length-of o)))
        (cond ((eql len 0)
               (arr-set-length o 0)
               :undefined)
              (t
               (let ((first (arr-get o 0)))
                 (arr-move-forward o 1 0 (1- len))
                 (arr-delete o (1- len))
                 (arr-set-length o (1- len))
                 first)))))

    (defnative proto "unshift" 1 (this &argc argc)
      (let* ((o (to-object this))
             (len (length-of o)))
        (cond
          ((= argc 0)
           (arr-set-length o len)
           (norm-int len))
          ((and (arr-fast-p o) (< (+ len argc) +arr-fast-limit+))
           (let* ((args (collect-args %argc %a0 %a1 %a2 %a3 %rest))
                  (e (obj-elements o))
                  (m (if e (min len (length e)) 0)) ; the stored prefix
                  (target e))
             (declare (fixnum m))
             (when (or (null e) (< (length e) (+ m argc)))
               (setf target (make-holes (+ m argc (ash m -1) 4))))
             (loop for i of-type fixnum from (1- m) downto 0
                   do (setf (svref target (+ i argc)) (svref e i)))
             (replace target args)
             (setf (obj-elements o) target
                   (js-array-length o) (+ len argc))
             (+ len argc)))
          (t
           (let ((args (collect-args %argc %a0 %a1 %a2 %a3 %rest)))
             (when (> (+ len argc) +arr-max-length+) (arr-length-overflow))
             (arr-move-backward o 0 argc len)
             (dotimes (j argc)
               (arr-put o j (svref args j)))
             (arr-set-length o (+ len argc))
             (norm-int (+ len argc)))))))

    (defnative proto "reverse" 0 (this)
      (let* ((o (to-object this))
             (len (length-of o)))
        (cond
          ((and (arr-fast-p o)
                (or (null (obj-elements o)) (<= len (length (obj-elements o)))))
           (let ((e (obj-elements o)))
             (when e
               (let ((i 0) (j (1- len)))
                 (declare (fixnum i j))
                 (loop while (< i j)
                       do (rotatef (svref e i) (svref e j))
                          (incf i) (decf j))))))
          (t
           (let ((middle (floor len 2))
                 (lower 0))
             (loop
               (when (>= lower middle) (return))
               (let* ((upper (- len lower 1))
                      (lk (arr-key lower))
                      (uk (arr-key upper))
                      (lower-exists (js-has-property o lk))
                      (lower-value (if lower-exists (js-get o lk o) nil))
                      (upper-exists (js-has-property o uk))
                      (upper-value (if upper-exists (js-get o uk o) nil)))
                 (cond ((and lower-exists upper-exists)
                        (js-put o lk upper-value)
                        (js-put o uk lower-value))
                       (upper-exists
                        (js-put o lk upper-value)
                        (js-delete-or-throw o uk))
                       (lower-exists
                        (js-delete-or-throw o lk)
                        (js-put o uk lower-value)))
                 (if (or lower-exists upper-exists)
                     (incf lower)
                     (let* ((next (arr-next-present o (1+ lower) middle))
                            (prev (arr-prev-present o (1- upper) (- len middle)))
                            (candidate (min next (- len 1 prev))))
                       (setf lower (if (> candidate lower) candidate (1+ lower))))))))))
        o))

    (defnative proto "fill" 1 (this value start end)
      (let* ((o (to-object this))
             (len (length-of o))
             (k (arr-relative-index start len))
             (final (relative-index end len len)))
        (cond
          ((>= k final))
          ((and (arr-fast-p o) (obj-elements o)
                (<= final (js-array-length o))
                (<= final (length (obj-elements o))))
           (fill (the simple-vector (obj-elements o)) value :start k :end final))
          (t
           (loop while (< k final)
                 do (arr-put o k value)
                    (incf k))))
        o))

    (defnative proto "copyWithin" 2 (this target start end)
      (let* ((o (to-object this))
             (len (length-of o))
             (to (arr-relative-index target len))
             (from (arr-relative-index start len))
             (final (relative-index end len len))
             (count (min (- final from) (- len to))))
        (when (> count 0)
          (if (and (< from to) (< to (+ from count)))
              (arr-move-backward o from to count)
              (arr-move-forward o from to count)))
        o))

    (defnative proto "splice" 2 (this start delete-count &argc argc)
      (let* ((o (to-object this))
             (len (length-of o))
             (actual-start (arr-relative-index start len))
             (item-count (max (- argc 2) 0))
             (actual-delete-count
               (cond ((= argc 0) 0)
                     ((= argc 1) (- len actual-start))
                     (t (let ((dc (to-integer-or-infinity delete-count)))
                          (cond ((not (integerp dc))
                                 (if (> dc 0d0) (- len actual-start) 0))
                                (t (min (max dc 0) (- len actual-start))))))))
             (new-len (+ len item-count (- actual-delete-count)))
             (items (if (> argc 2) (collect-args %argc %a0 %a1 %a2 %a3 %rest) nil))
             (tail (- len actual-start actual-delete-count)))
        (when (> new-len +arr-max-length+) (arr-length-overflow))
        (multiple-value-bind (a fresh) (array-species-create o actual-delete-count nil)
          (cond
            ((and fresh
                  (arr-fast-p o)
                  (eql (js-array-length o) len)
                  (obj-elements o)
                  (<= len (length (obj-elements o)))
                  (< new-len +arr-fast-limit+))
             (let ((e (obj-elements o)))
               (declare (simple-vector e))
               (when (> actual-delete-count 0)
                 (setf (obj-elements a)
                       (subseq e actual-start (+ actual-start actual-delete-count))))
               (cond
                 ((< item-count actual-delete-count)
                  (let ((from (+ actual-start actual-delete-count))
                        (to (+ actual-start item-count)))
                    (declare (fixnum from to))
                    (dotimes (i tail)
                      (setf (svref e (+ to i)) (svref e (+ from i))))
                    (fill e '%hole :start new-len :end len)))
                 ((> item-count actual-delete-count)
                  (let ((from (+ actual-start actual-delete-count))
                        (to (+ actual-start item-count))
                        (target e))
                    (declare (fixnum from to))
                    (when (< (length e) new-len)
                      (setf target (make-holes (+ new-len (ash new-len -1) 4)))
                      (replace target e :end2 actual-start))
                    (loop for i of-type fixnum from (1- tail) downto 0
                          do (setf (svref target (+ to i)) (svref e (+ from i))))
                    (setf e target
                          (obj-elements o) target))))
               (dotimes (i item-count)
                 (setf (svref e (+ actual-start i)) (svref items (+ i 2))))
               (setf (js-array-length o) new-len)
               a))
            (t
             (arr-do-present (i v o actual-start (+ actual-start actual-delete-count))
               (arr-create a (- i actual-start) v))
             (arr-set-length a actual-delete-count)
             (cond ((< item-count actual-delete-count)
                    (arr-move-forward o (+ actual-start actual-delete-count)
                                      (+ actual-start item-count) tail)
                    (arr-delete-range-down o len new-len))
                   ((> item-count actual-delete-count)
                    (arr-move-backward o (+ actual-start actual-delete-count)
                                       (+ actual-start item-count) tail)))
             (dotimes (i item-count)
               (arr-put o (+ actual-start i) (svref items (+ i 2))))
             (arr-set-length o new-len)
             a)))))

    (defnative proto "sort" 1 (this comparefn)
      (unless (eq comparefn :undefined) (arr-check-callable comparefn))
      (let* ((o (to-object this))
             (len (length-of o)))
        (multiple-value-bind (v n) (arr-collect o len t)
          (arr-sort-values v n comparefn)
          (cond
            ((and (arr-fast-p o)
                  (eql (js-array-length o) len)
                  (obj-elements o)
                  (<= len (length (obj-elements o))))
             (let ((e (obj-elements o)))
               (replace e v :end2 n)
               (fill e '%hole :start n :end len)))
            (t
             (dotimes (j n)
               (arr-put o j (svref v j)))
             ;; the indices that follow keep the holes
             (let ((k n))
               (loop
                 (when (>= k len) (return))
                 (cond ((js-has-property o (arr-key k))
                        (arr-delete o k)
                        (incf k))
                       (t (let ((next (arr-next-present o (1+ k) len)))
                            (setf k (if (> next k) next (1+ k))))))))))
          o)))

    ;; ---- Array.prototype: the copying variants
    (defnative proto "toReversed" 0 (this)
      (let* ((o (to-object this))
             (len (length-of o))
             (a (array-create len)))
        (dotimes (k len)
          (arr-create a k (arr-get o (- len k 1))))
        a))

    (defnative proto "toSorted" 1 (this comparefn)
      (unless (eq comparefn :undefined) (arr-check-callable comparefn))
      (let* ((o (to-object this))
             (len (length-of o))
             (a (array-create len nil)))
        (multiple-value-bind (v n) (arr-collect o len nil)
          (arr-sort-values v n comparefn)
          (when (> n 0) (setf (obj-elements a) v))
          a)))

    (defnative proto "toSpliced" 2 (this start skip-count &argc argc)
      (let* ((o (to-object this))
             (len (length-of o))
             (actual-start (arr-relative-index start len))
             (insert-count (max (- argc 2) 0))
             (actual-skip-count
               (cond ((= argc 0) 0)
                     ((= argc 1) (- len actual-start))
                     (t (let ((sc (to-integer-or-infinity skip-count)))
                          (cond ((not (integerp sc))
                                 (if (> sc 0d0) (- len actual-start) 0))
                                (t (min (max sc 0) (- len actual-start))))))))
             (new-len (+ len insert-count (- actual-skip-count)))
             (items (if (> argc 2) (collect-args %argc %a0 %a1 %a2 %a3 %rest) nil)))
        (when (> new-len +arr-max-length+) (arr-length-overflow))
        (let ((a (array-create new-len))
              (i 0)
              (r (+ actual-start actual-skip-count)))
          (loop while (< i actual-start)
                do (arr-create a i (arr-get o i))
                   (incf i))
          (dotimes (j insert-count)
            (arr-create a i (svref items (+ j 2)))
            (incf i))
          (loop while (< i new-len)
                do (arr-create a i (arr-get o r))
                   (incf i) (incf r))
          a)))

    (defnative proto "with" 2 (this index value)
      (let* ((o (to-object this))
             (len (length-of o))
             (rel (to-integer-or-infinity index))
             (actual (cond ((not (integerp rel)) -1)
                           ((>= rel 0) rel)
                           (t (+ len rel)))))
        (when (or (< actual 0) (>= actual len))
          (throw-range-error "Invalid index : ~A" (display (to-number index))))
        (let ((a (array-create len)))
          (dotimes (k len)
            (arr-create a k (if (eql k actual) value (arr-get o k))))
          a)))

    ;; ---- @@unscopables
    (let ((list (make-object :null)))
      (dolist (name '("at" "copyWithin" "entries" "fill" "find" "findIndex" "findLast"
                      "findLastIndex" "flat" "flatMap" "includes" "keys" "toReversed"
                      "toSorted" "toSpliced" "values"))
        (create-data-property list (intern-key name) t))
      (put proto *symbol-unscopables* list +attr-configurable+))))
