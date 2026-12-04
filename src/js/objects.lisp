;;;; The internal methods of objects: [[Get]], [[Set]], [[DefineOwnProperty]]
;;;; and the others, for ordinary objects and Arrays, with the dispatch to
;;;; the vtable of exotic objects.
;;;;
;;;; A KEY argument is always a property key: a non-negative integer (an
;;;; array index), a PKEY or a JS-SYMBOL.  See TO-PROPERTY-KEY.

(defpackage :clairn/js/objects
  (:use :cl :clairn.util)
  (:import-from :clairn/js/types #:*depth* #:*exception* #:*vm* #:+attr-accessor+
                #:+attr-configurable+ #:+attr-default+ #:+attr-enumerable+ #:+attr-writable+
                #:accessor #:accessor-descriptor-p #:accessor-getter #:accessor-setter
                #:data-descriptor-p #:desc-configurable #:desc-enumerable #:desc-getter
                #:desc-setter #:desc-value #:desc-writable #:fn-call #:fn-construct
                #:js-array-length #:js-array-length-writable #:js-array-p #:js-function-p
                #:js-object-p #:js-set #:js-symbol-p #:js-symbol-registry-key #:key #:make-accessor
                #:make-descriptor #:obj-elements #:obj-shape #:obj-slots #:pkey-name #:present-p
                #:prop-cell-attrs #:prop-cell-p #:prop-cell-value #:shape #:shape-dict
                #:shape-extensible #:shape-info #:shape-key #:shape-parent #:shape-proto
                #:shape-vtable #:vm #:vm-depth #:vm-positions #:vm-throw-position #:vm-throw-value
                #:vtable-define-own-property #:vtable-delete #:vtable-get #:vtable-get-own-property
                #:vtable-get-prototype-of #:vtable-has-property #:vtable-is-extensible
                #:vtable-own-keys #:vtable-prevent-extensions #:vtable-set
                #:vtable-set-prototype-of)
  (:import-from :clairn/js/shapes #:%hole #:add-property #:change-property-attrs #:element-keys
                #:element-own #:element-remove #:element-store #:info-attrs #:info-index
                #:object-to-dictionary #:remove-property #:set-array-length
                #:set-object-shape-proto #:shape-key-list #:shape-lookup)
  (:export #:%call #:%js-throw #:%lazy #:%private #:%thrown #:call-getter #:call0 #:call1 #:call2
           #:call3 #:callable-p #:constructor-p #:create-data-property
           #:create-data-property-or-throw #:define-data-property #:descriptor-from #:exotic-get
           #:get-method #:get-named #:has-own-property #:js-define-own-property #:js-delete
           #:js-delete-or-throw #:js-get #:js-get-own-property #:js-get-prototype-of
           #:js-has-property #:js-is-extensible #:js-own-keys #:js-prevent-extensions #:js-put
           #:js-set #:js-set-prototype-of #:js-throw #:js-try #:key-display #:key-to-value
           #:mark-position #:mark-position-if #:ordinary-define-own-property #:ordinary-delete
           #:ordinary-own #:ordinary-own-keys #:ordinary-prevent-extensions #:ordinary-store
           #:own-enumerable-string-keys #:own-property #:set-integrity-level #:set-on-receiver
           #:test-integrity-level #:validate-and-apply-descriptor)
  ;; Forward declarations: this file calls these first; their definitions are in convert.lisp,
  ;; function.lisp (which import them from here).
  (:export #:get-value #:integer-to-js-string #:materialize-lazy #:norm-int #:same-value
           #:throw-not-callable #:throw-range-error #:throw-type-error #:to-number #:to-uint32))
(in-package :clairn/js/objects)

;;; ---- throwing

(defun current-position (vm)
  "The position (SOURCE . offset) of the statement that runs: that of the
innermost call that has one (a native function has none)."
  (let ((positions (vm-positions vm)))
    (loop for d of-type fixnum from (min (vm-depth vm) (1- (length positions))) downto 0
          do (let ((p (svref positions d)))
               (when p (return p))))))

(defmacro mark-position (vm position)
  "Record POSITION, (SOURCE . offset), as where the call that runs in VM is:
an exception thrown now is reported there, and a stack trace shows it."
  `(let ((%vm ,vm))
     (setf (svref (vm-positions %vm) (vm-depth %vm)) ,position)))

(defun mark-position-if (position)
  "MARK-POSITION in *VM* when POSITION is not NIL (on the way to an exception)."
  (when position (mark-position *vm* position)))

(defun js-throw (value)
  "Throw the JavaScript value VALUE."
  (setf *exception* value)
  (let ((vm *vm*))
    (setf (vm-throw-value vm) value
          (vm-throw-position vm) (current-position vm)))
  (throw '%js-throw '%thrown))

(defmacro js-try (form (var) &body handler)
  "Evaluate FORM; when it throws a JavaScript exception, evaluate HANDLER
with VAR bound to the thrown value."
  (let ((r (gensym)) (depth (gensym)))
    `(let* ((,depth *depth*)
            (,r (catch '%js-throw ,form)))
       (if (eq ,r '%thrown)
           (let ((,var *exception*))
             ,@(loop while (and (consp (car handler)) (eq (caar handler) 'declare))
                     collect (pop handler))
             (setf *depth* ,depth)
             ,@handler)
           ,r))))

(defmacro js-finally (form &body cleanup)
  "Evaluate FORM, then CLEANUP whether FORM returns or throws a JavaScript
exception (which is thrown again after CLEANUP)."
  (let ((r (gensym)) (depth (gensym)) (e (gensym)))
    `(let* ((,depth *depth*)
            (,r (catch '%js-throw ,form)))
       (if (eq ,r '%thrown)
           (let ((,e *exception*))
             (setf *depth* ,depth)
             ,@cleanup
             (js-throw ,e))
           (progn ,@cleanup ,r)))))

;;; ---- calling (the full protocol is in function.lisp)

(defmacro %call (f this argc &optional (a0 :undefined) (a1 :undefined) (a2 :undefined)
                                (a3 :undefined) (rest nil))
  (let ((fn (gensym)) (c (gensym)))
    `(let* ((,fn ,f)
            (,c (if (js-function-p ,fn) (fn-call ,fn) nil)))
       (if ,c
           (funcall (the function ,c) ,fn ,this ,argc ,a0 ,a1 ,a2 ,a3 ,rest)
           (throw-not-callable ,fn)))))

(declaim (inline call0 call1 call2 call3))
(defun call0 (f this) (%call f this 0))
(defun call1 (f this a) (%call f this 1 a))
(defun call2 (f this a b) (%call f this 2 a b))
(defun call3 (f this a b c) (%call f this 3 a b c))

(declaim (inline callable-p))
(defun callable-p (x)
  (and (js-function-p x) (fn-call x) t))

(defun constructor-p (x)
  (and (js-function-p x) (fn-construct x) t))

;;; ---- own properties of ordinary objects

(defun ordinary-own (object key)
  "Two values: the value (an ACCESSOR for an accessor property) and the
attributes of the own property KEY of the ordinary OBJECT; the attributes
are NIL when it has none."
  (if (integerp key)
      (element-own object key)
      (let ((info (shape-lookup (obj-shape object) key)))
        (cond ((>= info 0)
               (let ((v (svref (obj-slots object) (info-index info))))
                 (when (eq v '%lazy) (setf v (materialize-lazy object key)))
                 (values v (info-attrs info))))
              ((and (eq key (key "length")) (js-array-p object))
               (values (norm-int (js-array-length object))
                       (if (js-array-length-writable object) +attr-writable+ 0)))
              (t (values nil nil))))))

(defun ordinary-store (object key value attrs)
  "Create or overwrite the own property KEY of the ordinary OBJECT."
  (if (integerp key)
      (progn
        (element-store object key value attrs)
        (when (and (js-array-p object) (>= key (js-array-length object)))
          (setf (js-array-length object) (1+ key))))
      (let ((info (shape-lookup (obj-shape object) key)))
        (cond ((< info 0) (add-property object key value attrs))
              (t (unless (= (info-attrs info) attrs)
                   (change-property-attrs object key attrs))
                 (setf (svref (obj-slots object) (info-index info)) value)))))
  t)

(defun descriptor-from (value attrs)
  (if (logtest attrs +attr-accessor+)
      (make-descriptor :getter (accessor-getter value) :setter (accessor-setter value)
                       :enumerable (logtest attrs +attr-enumerable+)
                       :configurable (logtest attrs +attr-configurable+))
      (make-descriptor :value value
                       :writable (logtest attrs +attr-writable+)
                       :enumerable (logtest attrs +attr-enumerable+)
                       :configurable (logtest attrs +attr-configurable+))))

(defun js-get-own-property (object key)
  "[[GetOwnProperty]]: a DESCRIPTOR or NIL."
  (let ((vt (shape-vtable (obj-shape object))))
    (if (and vt (vtable-get-own-property vt))
        (funcall (vtable-get-own-property vt) object key)
        (multiple-value-bind (value attrs) (ordinary-own object key)
          (and attrs (descriptor-from value attrs))))))

(defun own-property (object key)
  "Like ORDINARY-OWN, for any object."
  (let ((vt (shape-vtable (obj-shape object))))
    (if (and vt (vtable-get-own-property vt))
        (let ((d (funcall (vtable-get-own-property vt) object key)))
          (if d
              (let ((attrs (logior (if (eq (desc-enumerable d) t) +attr-enumerable+ 0)
                                   (if (eq (desc-configurable d) t) +attr-configurable+ 0))))
                (if (accessor-descriptor-p d)
                    (values (make-accessor (if (present-p (desc-getter d)) (desc-getter d) :undefined)
                                           (if (present-p (desc-setter d)) (desc-setter d) :undefined))
                            (logior attrs +attr-accessor+))
                    (values (if (present-p (desc-value d)) (desc-value d) :undefined)
                            (logior attrs (if (eq (desc-writable d) t) +attr-writable+ 0)))))
              (values nil nil)))
        (ordinary-own object key))))

(defun has-own-property (object key)
  (nth-value 1 (own-property object key)))

;;; ---- [[DefineOwnProperty]]

(defun validate-and-apply-descriptor (object key desc cur-value cur-attrs extensible)
  "ValidateAndApplyPropertyDescriptor.  CUR-ATTRS is NIL when there is no
current property.  With OBJECT NIL nothing is stored.  Returns a boolean."
  (flet ((flag (x default) (if (present-p x) (and x t) default)))
    (cond
      ((null cur-attrs)
       (cond ((not extensible) nil)
             (t
              (when object
                (let ((attrs (logior (if (flag (desc-enumerable desc) nil) +attr-enumerable+ 0)
                                     (if (flag (desc-configurable desc) nil) +attr-configurable+ 0))))
                  (if (accessor-descriptor-p desc)
                      (ordinary-store object key
                                      (make-accessor (if (present-p (desc-getter desc)) (desc-getter desc) :undefined)
                                                     (if (present-p (desc-setter desc)) (desc-setter desc) :undefined))
                                      (logior attrs +attr-accessor+))
                      (ordinary-store object key
                                      (if (present-p (desc-value desc)) (desc-value desc) :undefined)
                                      (logior attrs (if (flag (desc-writable desc) nil) +attr-writable+ 0))))))
              t)))
      (t
       (let ((cur-accessor (logtest cur-attrs +attr-accessor+))
             (cur-configurable (logtest cur-attrs +attr-configurable+))
             (cur-enumerable (logtest cur-attrs +attr-enumerable+))
             (cur-writable (logtest cur-attrs +attr-writable+)))
         (cond
           ((and (not cur-configurable)
                 (or (eq (desc-configurable desc) t)
                     (and (present-p (desc-enumerable desc))
                          (not (eq (and (desc-enumerable desc) t) cur-enumerable)))
                     (and (accessor-descriptor-p desc) (not cur-accessor))
                     (and (data-descriptor-p desc) cur-accessor)
                     (and cur-accessor
                          (or (and (present-p (desc-getter desc))
                                   (not (same-value (desc-getter desc) (accessor-getter cur-value))))
                              (and (present-p (desc-setter desc))
                                   (not (same-value (desc-setter desc) (accessor-setter cur-value))))))
                     (and (not cur-accessor) (not cur-writable)
                          (or (eq (desc-writable desc) t)
                              (and (present-p (desc-value desc))
                                   (not (same-value (desc-value desc) cur-value)))))))
            nil)
           (t
            (when object
              (let ((attrs (logior (if (flag (desc-enumerable desc) cur-enumerable) +attr-enumerable+ 0)
                                   (if (flag (desc-configurable desc) cur-configurable) +attr-configurable+ 0))))
                (cond ((accessor-descriptor-p desc)
                       (ordinary-store
                        object key
                        (make-accessor
                         (cond ((present-p (desc-getter desc)) (desc-getter desc))
                               (cur-accessor (accessor-getter cur-value))
                               (t :undefined))
                         (cond ((present-p (desc-setter desc)) (desc-setter desc))
                               (cur-accessor (accessor-setter cur-value))
                               (t :undefined)))
                        (logior attrs +attr-accessor+)))
                      ((data-descriptor-p desc)
                       (ordinary-store
                        object key
                        (cond ((present-p (desc-value desc)) (desc-value desc))
                              (cur-accessor :undefined)
                              (t cur-value))
                        (logior attrs
                                (if (flag (desc-writable desc) (and (not cur-accessor) cur-writable))
                                    +attr-writable+ 0))))
                      (t                ; generic: only the flags change
                       (ordinary-store object key cur-value
                                       (logior attrs
                                               (if cur-accessor +attr-accessor+ 0)
                                               (if (and (not cur-accessor) cur-writable)
                                                   +attr-writable+ 0)))))))
            t)))))))

(defun array-define-length (array desc)
  "ArraySetLength."
  (cond
    ((not (present-p (desc-value desc)))
     ;; only the attributes
     (cond ((eq (desc-configurable desc) t) nil)
           ((eq (desc-enumerable desc) t) nil)
           ((accessor-descriptor-p desc) nil)
           ((and (eq (desc-writable desc) t) (not (js-array-length-writable array))) nil)
           (t (when (and (present-p (desc-writable desc)) (not (desc-writable desc)))
                (setf (js-array-length-writable array) nil))
              t)))
    (t
     (let ((new-len (to-uint32 (desc-value desc)))
           (number-len (to-number (desc-value desc))))
       (unless (= new-len number-len)
         (throw-range-error "Invalid array length"))
       (cond ((eq (desc-configurable desc) t) nil)
             ((eq (desc-enumerable desc) t) nil)
             ((accessor-descriptor-p desc) nil)
             ((and (eq (desc-writable desc) t) (not (js-array-length-writable array))) nil)
             ((= new-len (js-array-length array))
              (when (and (present-p (desc-writable desc)) (not (desc-writable desc)))
                (setf (js-array-length-writable array) nil))
              t)
             ((not (js-array-length-writable array)) nil)
             (t
              (let ((ok (set-array-length array new-len)))
                (when (and (present-p (desc-writable desc)) (not (desc-writable desc)))
                  (setf (js-array-length-writable array) nil))
                ok)))))))

(defun ordinary-define-own-property (object key desc)
  (cond ((and (js-array-p object) (eq key (key "length")))
         (array-define-length object desc))
        ((and (js-array-p object) (integerp key)
              (>= key (js-array-length object))
              (not (js-array-length-writable object)))
         nil)
        (t
         (multiple-value-bind (value attrs) (ordinary-own object key)
           (validate-and-apply-descriptor object key desc value attrs
                                          (shape-extensible (obj-shape object)))))))

(defun js-define-own-property (object key desc &optional throw)
  "[[DefineOwnProperty]].  Returns a boolean; with THROW, throws a TypeError
instead of returning false."
  (let* ((vt (shape-vtable (obj-shape object)))
         (ok (if (and vt (vtable-define-own-property vt))
                 (funcall (vtable-define-own-property vt) object key desc)
                 (ordinary-define-own-property object key desc))))
    (when (and throw (not ok))
      (throw-type-error "Cannot define property ~A" (key-display key)))
    ok))

(defun define-data-property (object key value &optional (attrs +attr-default+) throw)
  "Define the data property KEY of any OBJECT with ATTRS."
  (let ((shape (obj-shape object)))
    (if (and (null (shape-vtable shape)) (not (js-array-p object))
             (not (integerp key))
             (shape-extensible shape)
             (< (shape-lookup shape key) 0))
        (progn (add-property object key value attrs) t)
        (js-define-own-property
         object key
         (make-descriptor :value value
                          :writable (logtest attrs +attr-writable+)
                          :enumerable (logtest attrs +attr-enumerable+)
                          :configurable (logtest attrs +attr-configurable+))
         throw))))

(defun create-data-property (object key value)
  "CreateDataProperty: a boolean."
  (define-data-property object key value +attr-default+ nil))

(defun create-data-property-or-throw (object key value)
  (define-data-property object key value +attr-default+ t))

;;; ---- [[Get]]

(defun call-getter (accessor receiver)
  (let ((getter (accessor-getter accessor)))
    (if (eq getter :undefined)
        :undefined
        (call0 getter receiver))))

(defun exotic-get (object key receiver)
  (let ((vt (shape-vtable (obj-shape object))))
    (if (vtable-get vt)
        (funcall (vtable-get vt) object key receiver)
        (multiple-value-bind (value attrs) (own-property object key)
          (cond ((null attrs)
                 (let ((parent (js-get-prototype-of object)))
                   (if (eq parent :null)
                       :undefined
                       (js-get parent key receiver))))
                ((logtest attrs +attr-accessor+) (call-getter value receiver))
                (t value))))))

(defun get-named (object key receiver)
  (declare (optimize speed))
  (let ((o object))
    (loop
      (let ((shape (obj-shape o)))
        (when (shape-vtable shape)
          (return (exotic-get o key receiver)))
        (let ((info (shape-lookup shape key)))
          (declare (fixnum info))
          (when (>= info 0)
            (let ((v (svref (obj-slots o) (info-index info))))
              (return (cond ((logtest info +attr-accessor+) (call-getter v receiver))
                            ((eq v '%lazy) (materialize-lazy o key))
                            (t v))))))
        (when (and (eq key (key "length")) (js-array-p o))
          (return (norm-int (js-array-length o))))
        (let ((p (shape-proto shape)))
          (if (eq p :null)
              (return :undefined)
              (setf o p)))))))

(defun get-element (object index receiver)
  (declare (optimize speed))
  (let ((o object))
    (loop
      (let ((shape (obj-shape o)))
        (when (shape-vtable shape)
          (return (exotic-get o index receiver)))
        (let ((e (obj-elements o)))
          (cond ((null e))
                ((simple-vector-p e)
                 (when (and (typep index 'fixnum) (< index (length e)))
                   (let ((v (svref e index)))
                     (unless (eq v '%hole) (return v)))))
                (t (let ((v (gethash index e '%hole)))
                     (unless (eq v '%hole)
                       (return (cond ((not (prop-cell-p v)) v)
                                     ((logtest (prop-cell-attrs v) +attr-accessor+)
                                      (call-getter (prop-cell-value v) receiver))
                                     (t (prop-cell-value v)))))))))
        (let ((p (shape-proto shape)))
          (if (eq p :null)
              (return :undefined)
              (setf o p)))))))

(declaim (inline js-get))
(defun js-get (object key &optional (receiver object))
  "[[Get]] of the object OBJECT."
  (if (integerp key)
      (get-element object key receiver)
      (get-named object key receiver)))

;;; ---- [[Set]]

(defun set-on-receiver (receiver key value)
  "The end of OrdinarySet: the property was not found, or is a writable
data property of a prototype."
  (cond ((not (js-object-p receiver)) nil)
        (t
         (multiple-value-bind (cur attrs) (own-property receiver key)
           (declare (ignorable cur))
           (cond ((null attrs) (create-data-property receiver key value))
                 ((logtest attrs +attr-accessor+) nil)
                 ((not (logtest attrs +attr-writable+)) nil)
                 (t (js-define-own-property receiver key (make-descriptor :value value))))))))

(defun exotic-set (object key value receiver)
  (let ((vt (shape-vtable (obj-shape object))))
    (if (vtable-set vt)
        (funcall (vtable-set vt) object key value receiver)
        (multiple-value-bind (cur attrs) (own-property object key)
          (cond ((null attrs)
                 (let ((parent (js-get-prototype-of object)))
                   (if (eq parent :null)
                       (set-on-receiver receiver key value)
                       (js-set parent key value receiver))))
                ((logtest attrs +attr-accessor+)
                 (let ((setter (accessor-setter cur)))
                   (if (eq setter :undefined)
                       nil
                       (progn (call1 setter receiver value) t))))
                ((not (logtest attrs +attr-writable+)) nil)
                (t (set-on-receiver receiver key value)))))))

(defun set-array-length-value (array value)
  "array.length = VALUE"
  (let ((n (to-uint32 value)))
    (unless (= n (to-number value))
      (throw-range-error "Invalid array length"))
    (cond ((not (js-array-length-writable array)) nil)
          (t (set-array-length array n)))))

(defun set-named (object key value receiver)
  (declare (optimize speed))
  (let ((o object))
    (loop
      (let ((shape (obj-shape o)))
        (when (shape-vtable shape)
          (return (exotic-set o key value receiver)))
        (let ((info (shape-lookup shape key)))
          (declare (fixnum info))
          (when (>= info 0)
            (return
              (cond ((logtest info +attr-accessor+)
                     (let ((setter (accessor-setter (svref (obj-slots o) (info-index info)))))
                       (if (eq setter :undefined)
                           nil
                           (progn (call1 setter receiver value) t))))
                    ((not (logtest info +attr-writable+)) nil)
                    ((eq o receiver)
                     (setf (svref (obj-slots o) (info-index info)) value)
                     t)
                    (t (set-on-receiver receiver key value))))))
        (when (and (eq key (key "length")) (js-array-p o))
          (return (if (eq o receiver)
                      (set-array-length-value o value)
                      (set-on-receiver receiver key value))))
        (let ((p (shape-proto shape)))
          (when (eq p :null)
            (return
              (if (and (eq receiver object)
                       (not (js-array-p object)))
                  ;; OBJECT is ordinary and has no such property
                  (if (shape-extensible (obj-shape object))
                      (progn (add-property object key value +attr-default+) t)
                      nil)
                  (set-on-receiver receiver key value))))
          (setf o p))))))

(defun set-element (object index value receiver)
  (declare (optimize speed))
  (let ((o object))
    (loop
      (let ((shape (obj-shape o)))
        (when (shape-vtable shape)
          (return (exotic-set o index value receiver)))
        (let ((e (obj-elements o)))
          (cond ((null e))
                ((simple-vector-p e)
                 (when (and (typep index 'fixnum) (< index (length e))
                            (not (eq (svref e index) '%hole)))
                   (return (if (eq o receiver)
                               (progn (setf (svref e index) value) t)
                               (set-on-receiver receiver index value)))))
                (t (let ((v (gethash index e '%hole)))
                     (unless (eq v '%hole)
                       (return
                         (cond ((not (prop-cell-p v))
                                (if (eq o receiver)
                                    (progn (setf (gethash index e) value) t)
                                    (set-on-receiver receiver index value)))
                               ((logtest (prop-cell-attrs v) +attr-accessor+)
                                (let ((setter (accessor-setter (prop-cell-value v))))
                                  (if (eq setter :undefined)
                                      nil
                                      (progn (call1 setter receiver value) t))))
                               ((not (logtest (prop-cell-attrs v) +attr-writable+)) nil)
                               ((eq o receiver) (setf (prop-cell-value v) value) t)
                               (t (set-on-receiver receiver index value)))))))))
        (let ((p (shape-proto shape)))
          (when (eq p :null)
            (return
              (if (and (eq receiver object))
                  (cond ((not (shape-extensible (obj-shape object))) nil)
                        ((js-array-p object)
                         (cond ((< index (the integer (js-array-length object)))
                                (element-store object index value +attr-default+)
                                t)
                               ((not (js-array-length-writable object)) nil)
                               (t (element-store object index value +attr-default+)
                                  (setf (js-array-length object) (1+ index))
                                  t)))
                        (t (element-store object index value +attr-default+) t))
                  (set-on-receiver receiver index value))))
          (setf o p))))))

(declaim (inline js-set))
(defun js-set (object key value &optional (receiver object))
  "[[Set]] of the object OBJECT: a boolean."
  (if (integerp key)
      (set-element object key value receiver)
      (set-named object key value receiver)))

(defun js-put (object key value)
  "Set(O, P, V, true): throws a TypeError when the property cannot be set."
  (or (js-set object key value object)
      (throw-type-error "Cannot assign to read only property '~A'" (key-display key))))

;;; ---- [[HasProperty]], [[Delete]]

(defun js-has-property (object key)
  (let ((o object))
    (loop
      (let* ((shape (obj-shape o))
             (vt (shape-vtable shape)))
        (cond ((and vt (vtable-has-property vt))
               (return (funcall (vtable-has-property vt) o key)))
              ((has-own-property o key) (return t))
              (t (let ((p (if vt (js-get-prototype-of o) (shape-proto shape))))
                   (if (eq p :null) (return nil) (setf o p)))))))))

(defun ordinary-delete (object key)
  (multiple-value-bind (value attrs) (ordinary-own object key)
    (declare (ignore value))
    (cond ((null attrs) t)
          ((not (logtest attrs +attr-configurable+)) nil)
          ((integerp key) (element-remove object key) t)
          (t (remove-property object key) t))))

(defun js-delete (object key)
  "[[Delete]]: a boolean."
  (let ((vt (shape-vtable (obj-shape object))))
    (if (and vt (vtable-delete vt))
        (funcall (vtable-delete vt) object key)
        (ordinary-delete object key))))

(defun js-delete-or-throw (object key)
  (or (js-delete object key)
      (throw-type-error "Cannot delete property '~A'" (key-display key))))

;;; ---- [[OwnPropertyKeys]]

(defun ordinary-own-keys (object)
  (let ((strings '()) (symbols '()))
    (dolist (k (shape-key-list (obj-shape object)))
      (cond ((not (js-symbol-p k)) (push k strings))
            ((eq (js-symbol-registry-key k) '%private))
            (t (push k symbols))))
    (nconc (element-keys object)
           (if (js-array-p object) (list (key "length")) nil)
           (nreverse strings)
           (nreverse symbols))))

(defun js-own-keys (object)
  "[[OwnPropertyKeys]]: a fresh list of property keys."
  (let ((vt (shape-vtable (obj-shape object))))
    (if (and vt (vtable-own-keys vt))
        (funcall (vtable-own-keys vt) object)
        (ordinary-own-keys object))))

(defun key-to-value (key)
  "The JavaScript value (a string or a symbol) of a property key."
  (cond ((integerp key) (integer-to-js-string key))
        ((js-symbol-p key) key)
        (t (pkey-name key))))

(defun key-display (key)
  (cond ((integerp key) (integer-to-js-string key))
        ((js-symbol-p key)
         (format nil "Symbol(~A)" (if (stringp (pkey-name key)) (pkey-name key) "")))
        (t (pkey-name key))))

(defun own-enumerable-string-keys (object)
  "The keys (integers and PKEYs) of the enumerable own properties of OBJECT
with string keys, in order."
  (let ((shape (obj-shape object)))
    (if (and (null (shape-vtable shape)) (not (shape-dict shape))
             (null (obj-elements object)))
        ;; fast: read the attributes off the shape
        (let ((keys '()))
          (loop for s = shape then (shape-parent s)
                while (shape-parent s)
                do (when (and (logtest (shape-info s) +attr-enumerable+)
                              (not (js-symbol-p (shape-key s))))
                     (push (shape-key s) keys)))
          keys)
        (loop for k in (js-own-keys object)
              when (and (not (js-symbol-p k))
                        (multiple-value-bind (v attrs) (own-property object k)
                          (declare (ignore v))
                          (and attrs (logtest attrs +attr-enumerable+))))
                collect k))))

;;; ---- prototypes and extensibility

(defun js-get-prototype-of (object)
  (let* ((shape (obj-shape object))
         (vt (shape-vtable shape)))
    (if (and vt (vtable-get-prototype-of vt))
        (funcall (vtable-get-prototype-of vt) object)
        (shape-proto shape))))

(defun ordinary-set-prototype-of (object proto)
  (let ((shape (obj-shape object)))
    (cond ((eq proto (shape-proto shape)) t)
          ((not (shape-extensible shape)) nil)
          (t
           ;; no cycles
           (let ((p proto))
             (loop
               (cond ((eq p :null) (return))
                     ((eq p object) (return-from ordinary-set-prototype-of nil))
                     ((let ((vt (shape-vtable (obj-shape p))))
                        (and vt (vtable-get-prototype-of vt)))
                      (return))
                     (t (setf p (shape-proto (obj-shape p)))))))
           (set-object-shape-proto object proto)
           t))))

(defun js-set-prototype-of (object proto)
  "[[SetPrototypeOf]]: a boolean."
  (let ((vt (shape-vtable (obj-shape object))))
    (if (and vt (vtable-set-prototype-of vt))
        (funcall (vtable-set-prototype-of vt) object proto)
        (ordinary-set-prototype-of object proto))))

(defun js-is-extensible (object)
  (let* ((shape (obj-shape object))
         (vt (shape-vtable shape)))
    (if (and vt (vtable-is-extensible vt))
        (funcall (vtable-is-extensible vt) object)
        (shape-extensible shape))))

(defun ordinary-prevent-extensions (object)
  (let ((shape (object-to-dictionary object)))
    (setf (shape-extensible shape) nil)
    t))

(defun js-prevent-extensions (object)
  (let ((vt (shape-vtable (obj-shape object))))
    (if (and vt (vtable-prevent-extensions vt))
        (funcall (vtable-prevent-extensions vt) object)
        (ordinary-prevent-extensions object))))

;;; ---- conveniences for the built-ins

(defun get-method (value key)
  "GetMethod: the function that is the property KEY of VALUE (any value
but undefined and null), or :undefined."
  (let ((f (get-value value key)))
    (cond ((or (eq f :undefined) (eq f :null)) :undefined)
          ((callable-p f) f)
          (t (throw-type-error "~A is not a function" (key-display key))))))

(defun test-integrity-level (object frozen)
  (and (not (js-is-extensible object))
       (dolist (k (js-own-keys object) t)
         (multiple-value-bind (v attrs) (own-property object k)
           (declare (ignore v))
           (when attrs
             (when (logtest attrs +attr-configurable+) (return nil))
             (when (and frozen (not (logtest attrs +attr-accessor+))
                        (logtest attrs +attr-writable+))
               (return nil)))))))

(defun set-integrity-level (object frozen)
  (unless (js-prevent-extensions object)
    (return-from set-integrity-level nil))
  (dolist (k (js-own-keys object) t)
    (if (not frozen)
        (js-define-own-property object k (make-descriptor :configurable nil) t)
        (multiple-value-bind (v attrs) (own-property object k)
          (declare (ignore v))
          (when attrs
            (js-define-own-property
             object k
             (if (logtest attrs +attr-accessor+)
                 (make-descriptor :configurable nil)
                 (make-descriptor :configurable nil :writable nil))
             t))))))
