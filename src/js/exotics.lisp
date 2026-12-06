;;;; The exotic objects the core needs: String objects and arguments
;;;; objects.  (Arrays are handled in objects.lisp; proxies, typed arrays,
;;;; module namespaces and host objects have their own files.)

(defpackage :clairn/js/exotics
  (:use :cl :clairn/util)
  (:import-from :clairn/js/types #:*realm* #:+attr-accessor+ #:+attr-enumerable+ #:+attr-none+ #:+no-slots+
                #:accessor-descriptor-p #:arguments-env #:arguments-map #:copy-descriptor
                #:desc-value #:desc-writable #:key #:make-descriptor #:make-js-wrapper
                #:make-vtable #:present-p #:realm-string-prototype #:wrapper-value)
  (:import-from :clairn/js/shapes #:root-shape)
  (:import-from :clairn/js/objects #:call-getter #:descriptor-from #:js-get #:js-get-prototype-of
                #:ordinary-define-own-property
                #:ordinary-delete #:ordinary-own #:ordinary-own-keys
                #:validate-and-apply-descriptor)
  (:import-from :clairn/js/convert #:char-string #:make-string-wrapper)
  (:export #:*arguments-vtable* #:make-string-wrapper #:make-string-wrapper-with-proto))
(in-package :clairn/js/exotics)

;;; ---- String objects

(defun string-wrapper-own (object key)
  (let ((string (wrapper-value object)))
    (cond ((and (integerp key) (< key (length string)))
           (make-descriptor :value (char-string (char string key))
                            :writable nil :enumerable t :configurable nil))
          ((eq key (key "length"))
           (make-descriptor :value (length string)
                            :writable nil :enumerable nil :configurable nil))
          (t (multiple-value-bind (value attrs) (ordinary-own object key)
               (and attrs (descriptor-from value attrs)))))))

(defun string-wrapper-get (object key receiver)
  "[[Get]] of a String object: as the ordinary one with STRING-WRAPPER-OWN,
without making the descriptor."
  (let ((string (wrapper-value object)))
    (cond ((and (integerp key) (< key (length string)))
           (char-string (char string key)))
          ((eq key (key "length")) (length string))
          (t (multiple-value-bind (value attrs) (ordinary-own object key)
               (cond ((null attrs)
                      (let ((parent (js-get-prototype-of object)))
                        (if (eq parent :null) :undefined (js-get parent key receiver))))
                     ((logtest attrs +attr-accessor+) (call-getter value receiver))
                     (t value)))))))

(defvar *string-wrapper-vtable*
  (make-vtable
   :name "String"
   :get-own-property #'string-wrapper-own
   :get #'string-wrapper-get
   :define-own-property
   (lambda (object key desc)
     (let ((string (wrapper-value object)))
       (cond ((and (integerp key) (< key (length string)))
              (validate-and-apply-descriptor nil key desc (char-string (char string key))
                                             +attr-enumerable+ nil))
             ((eq key (key "length"))
              (validate-and-apply-descriptor nil key desc (length string) +attr-none+ nil))
             (t (ordinary-define-own-property object key desc)))))
   :delete
   (lambda (object key)
     (let ((string (wrapper-value object)))
       (cond ((and (integerp key) (< key (length string))) nil)
             ((eq key (key "length")) nil)
             (t (ordinary-delete object key)))))
   :own-keys
   (lambda (object)
     (let* ((string (wrapper-value object))
            (n (length string))
            (ordinary (ordinary-own-keys object))
            (integers (remove-if-not #'integerp ordinary))
            (others (remove-if #'integerp ordinary)))
       (append (loop for i from 0 below n collect i)
               (remove-if (lambda (i) (< i n)) integers)
               (list (key "length"))
               others)))))

(defun make-string-wrapper-with-proto (string proto)
  (let ((o (make-js-wrapper :shape (root-shape proto *string-wrapper-vtable*)
                            :slots +no-slots+)))
    (setf (wrapper-value o) string)
    o))

(defun make-string-wrapper (string)
  (make-string-wrapper-with-proto string (realm-string-prototype *realm*)))

;;; ---- arguments objects whose elements alias the parameters

(defun arguments-mapped-slot (object key)
  (let ((map (arguments-map object)))
    (and (integerp key) map (< key (length map)) (svref map key))))

(defvar *arguments-vtable*
  (make-vtable
   :name "Arguments"
   :get-own-property
   (lambda (object key)
     (multiple-value-bind (value attrs) (ordinary-own object key)
       (and attrs
            (let ((slot (arguments-mapped-slot object key)))
              (descriptor-from (if slot (svref (arguments-env object) slot) value) attrs)))))
   :define-own-property
   (lambda (object key desc)
     (let ((slot (arguments-mapped-slot object key)))
       (cond
         ((null slot) (ordinary-define-own-property object key desc))
         (t
          ;; keep the stored value in step, so that making the property
          ;; read-only keeps the current value
          (let ((desc (if (and (not (present-p (desc-value desc)))
                               (present-p (desc-writable desc))
                               (not (desc-writable desc))
                               (not (accessor-descriptor-p desc)))
                          (let ((d (copy-descriptor desc)))
                            (setf (desc-value d) (svref (arguments-env object) slot))
                            d)
                          desc)))
            (and (ordinary-define-own-property object key desc)
                 (progn
                   (cond ((accessor-descriptor-p desc)
                          (setf (svref (arguments-map object) key) nil))
                         (t
                          (when (present-p (desc-value desc))
                            (setf (svref (arguments-env object) slot) (desc-value desc)))
                          (when (and (present-p (desc-writable desc))
                                     (not (desc-writable desc)))
                            (setf (svref (arguments-map object) key) nil))))
                   t)))))))
   :delete
   (lambda (object key)
     (let ((slot (arguments-mapped-slot object key)))
       (and (ordinary-delete object key)
            (progn (when slot (setf (svref (arguments-map object) key) nil))
                   t))))))
