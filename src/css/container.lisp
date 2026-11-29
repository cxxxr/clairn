;;;; Container queries (css-contain-3): the preludes of @container rules,
;;;; and how they are evaluated against the size of a query container.
;;;;
;;;; The size of a container is known only after layout.  The cascade
;;;; (cascade.lisp) reads it from the sizes that the last layout recorded
;;;; (UPDATE-CONTAINER-SIZES); the browser lays out again when they change.

(in-package :clairn.css)

(export '(container-query container-query-p container-query-name container-query-condition
          container-query-axes parse-container-prelude container-condition-matches-p))

(defstruct (container-query (:constructor make-container-query (name condition axes)))
  (name nil)          ; the container name it asks for (a string), or NIL
  (condition '())     ; the component values of the <container-condition>
  (axes '()))         ; what the size features need: :inline and/or :block

(defparameter *container-inline-features* '("width" "inline-size"))
(defparameter *container-block-features* '("height" "block-size"))
(defparameter *container-both-features* '("aspect-ratio" "orientation"))

(defun container-feature-base (name)
  (let ((name (ascii-downcase name)))
    (if (or (string-prefix-p "min-" name) (string-prefix-p "max-" name))
        (subseq name 4)
        name)))

(defun container-condition-axes (values)
  "The axes (:inline, :block) that the size features in VALUES need."
  (let ((axes '()) (stack (list values)))
    (loop while stack
          do (dolist (v (pop stack))
               (cond ((ident-p v)
                      (let ((base (container-feature-base (ident-name v))))
                        (cond ((member base *container-inline-features* :test #'string=)
                               (pushnew :inline axes))
                              ((member base *container-block-features* :test #'string=)
                               (pushnew :block axes))
                              ((member base *container-both-features* :test #'string=)
                               (pushnew :inline axes)
                               (pushnew :block axes)))))
                     ((and (consp v) (eq (car v) :block))
                      (push (cddr v) stack)))))
    axes))

(defun parse-container-prelude (prelude)
  "The CONTAINER-QUERY of the prelude of an @container rule, or NIL when
it is not valid."
  (let* ((values (strip-ws prelude))
         (first (first values))
         (name nil))
    (when (and (ident-p first)
               (not (member (value-keyword first) '(:not :and :or))))
      (when (member (value-keyword first) '(:none :initial :inherit :unset :default))
        (return-from parse-container-prelude nil))
      (setf name (ident-name first)
            values (strip-ws (rest values))))
    (when (and (null name) (null values))
      (return-from parse-container-prelude nil))
    ;; the condition: ( ... ), not ( ... ), functions, joined by and / or
    (unless (every (lambda (v)
                     (or (eq v :ws)
                         (ident-is v "not") (ident-is v "and") (ident-is v "or")
                         (and (consp v) (eq (car v) :block) (eql (cadr v) #\())
                         (fn-p v)))
                   values)
      (return-from parse-container-prelude nil))
    (make-container-query name values (container-condition-axes values))))

(defun container-condition-matches-p (query size type font-size)
  "True when the condition of QUERY holds for a container whose content box
is SIZE ((width . height) in px, or NIL when it has no box) and whose
container-type is TYPE (:size or :inline-size).  Lengths in em are relative
to FONT-SIZE."
  (let* ((width (and size (car size)))
         (height (and size (eq type :size) (cdr size)))
         (*query-em* font-size)
         (*query-feature*
           (lambda (name)
             (let ((name (ascii-downcase name)))
               (cond ((or (string= name "width") (string= name "inline-size")) width)
                     ((or (string= name "height") (string= name "block-size")) height)
                     ((string= name "aspect-ratio")
                      (and width height (plusp height) (/ width height)))
                     ((string= name "orientation")
                      (and width height (if (>= height width) :portrait :landscape)))
                     (t nil))))))
    (eq (eval-media-condition (container-query-condition query)) t)))
