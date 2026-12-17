;;;; WebAssembly: the types (WebAssembly 3.0: function references and GC).
;;;;
;;;; A value type is
;;;;   :i32 :i64 :f32 :f64 :v128          the numbers and vectors
;;;;   :funcref :externref :anyref ...    a nullable reference to an abstract
;;;;                                      heap type (*NULLABLE-ABSTRACT*)
;;;;   a WASM-REF                         any other reference: (ref ht) or
;;;;                                      (ref null $t), interned, so EQ
;;;; and while validating :UNKNOWN, the bottom of the stack of an
;;;; unreachable part.  A heap type is a keyword (:func :extern :any :eq
;;;; :i31 :struct :array :exn and the bottoms :nofunc :noextern :none
;;;; :noexn) or a DEFTYPE.
;;;;
;;;; A DEFTYPE is a defined type (function, structure or array) made
;;;; canonical: the recursion groups are equivalent when they are the same
;;;; up to the renaming of their own types (iso-recursive), and equivalent
;;;; groups have the same deftypes, in a table shared by all the modules.
;;;; So the equivalence of types is EQ, and a deftype is a subtype of
;;;; another when that one is in its chain of declared supertypes: each
;;;; deftype has the vector of its ancestors, indexed by depth.

(defpackage :clairn/js/wasm-types
  (:use :cl :clairn/util)
  (:export #:float-box-type-p #:deftype-array-p #:deftype-defaultable #:deftype-defaults #:deftype-fields
           #:deftype-final #:deftype-func-p #:deftype-kind #:deftype-mutables #:deftype-p
           #:deftype-packed #:deftype-params #:deftype-results #:deftype-struct-p
           #:deftype-super #:deftype-subtype-p #:make-ref-type #:ref-type-heap
           #:ref-type-nullable #:wasm-canonical-group #:wasm-defaultable-p #:wasm-func-deftype
           #:wasm-heap-bottom #:wasm-heap-top #:wasm-heap-subtype-p #:wasm-numeric-type-p
           #:wasm-ref-p #:wasm-ref-type-p #:wasm-storage-bits #:wasm-subtype-p
           #:wasm-type-string #:wasm-unpacked #:wasm-zero-value))
(in-package :clairn/js/wasm-types)

(defstruct (wasm-deftype (:conc-name deftype-) (:predicate deftype-p)
                         (:constructor %make-deftype (id kind)))
  (id 0)                                ; unique: names it in the keys of the groups
  kind                                  ; :func :struct :array
  (params #() :type simple-vector)      ; :func: value types
  (results #() :type simple-vector)
  (fields #() :type simple-vector)      ; :struct its fields, :array one: storage types
  (mutables #() :type simple-vector)    ; booleans, one per field
  (packed nil)                          ; NIL, or per field 8, 16 or NIL (a packed type)
  (defaults #() :type simple-vector)    ; the default value of each field
  (defaultable t)                       ; all the fields have a default value
  (super nil)                           ; the declared supertype, a DEFTYPE or NIL
  (final t)
  (depth 0 :type fixnum)                ; the length of the chain of supertypes
  (ancestors #() :type simple-vector)   ; the chain, from the root (index 0) to itself
  (ref nil)                             ; the WASM-REFs to it, made on demand
  (ref-null nil))

(defmethod print-object ((d wasm-deftype) stream)
  (print-unreadable-object (d stream :type t)
    (format stream "~(~A~) ~D" (deftype-kind d) (deftype-id d))))

(defstruct (wasm-ref (:constructor %make-wasm-ref (heap nullable)))
  heap nullable)

(defmethod print-object ((r wasm-ref) stream)
  (print-unreadable-object (r stream)
    (write-string (wasm-type-string r) stream)))

(declaim (inline deftype-func-p deftype-struct-p deftype-array-p))
(defun deftype-func-p (d) (eq (deftype-kind d) :func))
(defun deftype-struct-p (d) (eq (deftype-kind d) :struct))
(defun deftype-array-p (d) (eq (deftype-kind d) :array))

(defun float-box-type-p (type)
  "A struct with just one floating-point field and no possible access
through a supertype or subtype. Its field can be stored unboxed."
  (and (deftype-struct-p type) (deftype-final type) (null (deftype-super type))
       (= (length (deftype-fields type)) 1)
       (member (svref (deftype-fields type) 0) '(:f32 :f64))))

;;; ---- reference types

(defvar *nullable-abstract*
  '((:func . :funcref) (:extern . :externref) (:any . :anyref) (:eq . :eqref)
    (:i31 . :i31ref) (:struct . :structref) (:array . :arrayref) (:exn . :exnref)
    (:none . :nullref) (:nofunc . :nullfuncref) (:noextern . :nullexternref)
    (:noexn . :nullexnref))
  "heap type -> the keyword of the nullable reference to it")

(defvar *non-null-abstract*
  (mapcar (lambda (entry) (cons (car entry) (%make-wasm-ref (car entry) nil))) *nullable-abstract*)
  "heap type -> the WASM-REF (ref ht)")

(defun make-ref-type (heap nullable)
  "The value type of a reference to HEAP (a keyword or a DEFTYPE)."
  (cond ((deftype-p heap)
         (if nullable
             (or (deftype-ref-null heap) (setf (deftype-ref-null heap) (%make-wasm-ref heap t)))
             (or (deftype-ref heap) (setf (deftype-ref heap) (%make-wasm-ref heap nil)))))
        (nullable (cdr (assoc heap *nullable-abstract*)))
        (t (cdr (assoc heap *non-null-abstract*)))))

(defun ref-type-heap (type)
  "The heap type of the reference type TYPE, or NIL when it is not one."
  (if (wasm-ref-p type)
      (wasm-ref-heap type)
      (car (rassoc type *nullable-abstract*))))

(defun ref-type-nullable (type)
  (if (wasm-ref-p type) (wasm-ref-nullable type) t))

(defun wasm-ref-type-p (type)
  (or (wasm-ref-p type) (and (rassoc type *nullable-abstract*) t)))

(defun wasm-numeric-type-p (type)
  (member type '(:i32 :i64 :f32 :f64 :v128)))

(defun wasm-heap-top (heap)
  (cond ((deftype-p heap) (if (deftype-func-p heap) :func :any))
        (t (case heap
             ((:func :nofunc) :func)
             ((:extern :noextern) :extern)
             ((:exn :noexn) :exn)
             (t :any)))))

(defun wasm-heap-bottom (heap)
  (ecase (wasm-heap-top heap)
    (:func :nofunc) (:extern :noextern) (:exn :noexn) (:any :none)))

(declaim (inline deftype-subtype-p))
(defun deftype-subtype-p (a b)
  "The deftype A is B or declares it among its supertypes."
  (or (eq a b)
      (let ((d (deftype-depth b)))
        (and (> (deftype-depth a) d)
             (eq (svref (deftype-ancestors a) d) b)))))

(defun wasm-heap-subtype-p (a b)
  (cond ((eq a b) t)
        ((deftype-p b)
         (cond ((deftype-p a) (deftype-subtype-p a b))
               ((eq a :none) (not (deftype-func-p b)))
               ((eq a :nofunc) (deftype-func-p b))
               (t nil)))
        ((deftype-p a)
         (case b
           (:func (deftype-func-p a))
           (:any (not (deftype-func-p a)))
           (:eq (not (deftype-func-p a)))
           (:struct (deftype-struct-p a))
           (:array (deftype-array-p a))
           (t nil)))
        (t (case b
             (:any (member a '(:eq :i31 :struct :array :none)))
             (:eq (member a '(:i31 :struct :array :none)))
             ((:i31 :struct :array) (eq a :none))
             (:func (eq a :nofunc))
             (:extern (eq a :noextern))
             (:exn (eq a :noexn))
             (t nil)))))

(defun wasm-subtype-p (a b)
  "The value type A matches B (:UNKNOWN matches all)."
  (cond ((eq a b) t)
        ((eq a :unknown) t)
        ((or (wasm-numeric-type-p a) (wasm-numeric-type-p b)) nil)
        ((eq b :unknown) nil)
        (t (and (or (ref-type-nullable b) (not (ref-type-nullable a)))
                (wasm-heap-subtype-p (ref-type-heap a) (ref-type-heap b))
                t))))

(defun wasm-defaultable-p (type)
  (or (wasm-numeric-type-p type) (ref-type-nullable type)))

(defun wasm-zero-value (type)
  "The default value of TYPE (a value or storage type)."
  (case type
    ((:i32 :i64 :i8 :i16 :v128) 0)
    ((:f32 :f64) 0d0)
    (t :null)))

(defun wasm-unpacked (storage)
  (if (member storage '(:i8 :i16)) :i32 storage))

(defun wasm-storage-bits (storage)
  (case storage (:i8 8) (:i16 16) (t nil)))

(defun wasm-heap-string (heap)
  (if (deftype-p heap)
      (format nil "~D" (deftype-id heap))
      (string-downcase (symbol-name heap))))

(defun wasm-type-string (type)
  "The text format of a value or storage type (for the messages)."
  (cond ((wasm-ref-p type)
         (format nil "(ref ~:[~;null ~]~A)" (wasm-ref-nullable type)
                 (wasm-heap-string (wasm-ref-heap type))))
        ((keywordp type) (string-downcase (symbol-name type)))
        (t (princ-to-string type))))

;;; ---- canonical recursion groups

(defvar *wasm-rec-groups* (make-hash-table :test 'equal)
  "The key of a recursion group (a string) -> the vector of its DEFTYPEs.")

(defvar *wasm-deftype-count* 0)

;;; A recursion group as decoded: a list of subtypes
;;;   (final super-index composite)
;;; with composite (:func params results), (:struct fields) or
;;; (:array field), a field (storage . mutable), and in all of them the
;;; references (:ref nullable heap) with heap a keyword or a type index of
;;; the module (BASE and above: the group itself).

(defun wasm-group-key (group base types)
  (let ((out (make-string-output-stream))
        (n (length group)))
    (labels ((index (i)
               (cond ((< i base) (format out "#~D" (deftype-id (svref types i))))
                     ((< i (+ base n)) (format out "@~D" (- i base)))
                     (t (throw '%wasm-compile-error (format nil "unknown type ~D" i)))))
             (value (type)
               (if (consp type)
                   (destructuring-bind (nullable heap) (cdr type)
                     (write-string (if nullable "(n " "(r ") out)
                     (if (integerp heap) (index heap) (write-string (symbol-name heap) out))
                     (write-char #\) out))
                   (write-string (symbol-name type) out))
               (write-char #\Space out))
             (field (f)
               (write-string (if (cdr f) "m" "c") out)
               (value (car f))))
      (dolist (sub group)
        (destructuring-bind (final super composite) sub
          (write-string (if final "F" "O") out)
          (when super (index super))
          (ecase (first composite)
            (:func (write-string "f(" out)
             (mapc #'value (second composite))
             (write-string ";" out)
             (mapc #'value (third composite)))
            (:struct (write-string "s(" out) (mapc #'field (second composite)))
            (:array (write-string "a(" out) (field (second composite))))
          (write-string ")|" out))))
    (get-output-stream-string out)))

(defun wasm-field-matches-p (sub-storage sub-mutable super-storage super-mutable)
  (and (eq sub-mutable super-mutable)
       (if (wasm-storage-bits super-storage)
           (eq sub-storage super-storage)
           (and (not (wasm-storage-bits sub-storage))
                (if super-mutable
                    (eq sub-storage super-storage)
                    (wasm-subtype-p sub-storage super-storage))))))

(defun wasm-deftype-matches-p (sub super)
  "SUB may declare SUPER as its supertype (the structural rules)."
  (and (eq (deftype-kind sub) (deftype-kind super))
       (ecase (deftype-kind sub)
         (:func
          (let ((p1 (deftype-params sub)) (p2 (deftype-params super))
                (r1 (deftype-results sub)) (r2 (deftype-results super)))
            (and (= (length p1) (length p2)) (= (length r1) (length r2))
                 (every #'wasm-subtype-p p2 p1)
                 (every #'wasm-subtype-p r1 r2))))
         ((:struct :array)
          (let ((f1 (deftype-fields sub)) (f2 (deftype-fields super)))
            (and (>= (length f1) (length f2))
                 (if (deftype-array-p sub) (= (length f1) (length f2)) t)
                 (loop for i below (length f2)
                       always (wasm-field-matches-p (svref f1 i) (svref (deftype-mutables sub) i)
                                                    (svref f2 i) (svref (deftype-mutables super) i)))))))))

(defun wasm-canonical-group (group base types)
  "The canonical DEFTYPEs (a vector) of the recursion GROUP decoded at the
type index BASE of a module whose types so far are TYPES (a vector of
deftypes).  Throws %WASM-COMPILE-ERROR."
  (let ((key (wasm-group-key group base types)))
    (or (gethash key *wasm-rec-groups*)
        (let* ((n (length group))
               (new (make-array n)))
          (loop for sub in group
                for i from 0
                do (setf (svref new i)
                         (%make-deftype (incf *wasm-deftype-count*) (first (third sub)))))
          (labels ((fail (message) (throw '%wasm-compile-error message))
                   (at (i) (if (< i base) (svref types i) (svref new (- i base))))
                   (resolve (type)
                     (if (consp type)
                         (destructuring-bind (nullable heap) (cdr type)
                           (make-ref-type (if (integerp heap) (at heap) heap) nullable))
                         type)))
            (loop for (final super composite) in group
                  for i from 0
                  for d = (svref new i)
                  do (setf (deftype-final d) final)
                     (ecase (first composite)
                       (:func (setf (deftype-params d) (map 'simple-vector #'resolve (second composite))
                                    (deftype-results d) (map 'simple-vector #'resolve (third composite))))
                       ((:struct :array)
                        (let ((fields (if (eq (first composite) :array)
                                          (list (second composite))
                                          (second composite))))
                          (setf (deftype-fields d) (map 'simple-vector (lambda (f) (resolve (car f))) fields)
                                (deftype-mutables d) (map 'simple-vector (lambda (f) (and (cdr f) t)) fields)))))
                     (let ((s (and super (at super))))
                       (when (and super (>= super (+ base i)))
                         (fail (format nil "invalid supertype ~D of type ~D" super (+ base i))))
                       (setf (deftype-super d) s
                             (deftype-depth d) (if s (1+ (deftype-depth s)) 0)
                             (deftype-ancestors d) (concatenate 'simple-vector
                                                                (if s (deftype-ancestors s) #())
                                                                (vector d)))))
            (loop for d across new
                  for i from 0
                  for s = (deftype-super d)
                  do (when s
                       (when (deftype-final s)
                         (fail (format nil "type ~D extends a final type" (+ base i))))
                       (unless (wasm-deftype-matches-p d s)
                         (fail (format nil "type ~D does not match its supertype" (+ base i)))))
                     (let ((fields (deftype-fields d)))
                       (setf (deftype-defaults d) (map 'simple-vector #'wasm-zero-value fields)
                             (deftype-defaultable d) (every #'wasm-defaultable-p
                                                            (map 'list #'wasm-unpacked fields)))
                       (when (some #'wasm-storage-bits fields)
                         (setf (deftype-packed d) (map 'simple-vector #'wasm-storage-bits fields))))))
          (setf (gethash key *wasm-rec-groups*) new)))))

(defun wasm-func-deftype (params results)
  "The deftype of a final function type alone in its group (as the
JavaScript API makes them): PARAMS and RESULTS are lists of value types,
with no concrete references."
  (svref (wasm-canonical-group
          (list (list t nil (list :func
                                  (mapcar #'wasm-raw-type params)
                                  (mapcar #'wasm-raw-type results))))
          0 #())
         0))

(defun wasm-raw-type (type)
  (if (wasm-ref-type-p type)
      (list :ref (ref-type-nullable type) (ref-type-heap type))
      type))
