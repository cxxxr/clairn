;;;; Custom properties and var(): the custom properties of an element and
;;;; the substitution of var() in the values of properties.

(in-package :clairn.css)

;;; ---- custom properties and var()

;;; ---- registered custom properties (@property)
;;;
;;; A custom property registered with @property has a type (its syntax), an
;;; initial value, and inherits or not.  As Chrome: the root element (and an
;;; element without a parent) has the initial values; an element whose
;;; parent has another value of a property that does not inherit gets its
;;; initial value (CASCADE-AND-COMPUTE); an animation interpolates a value
;;; of a type that has one (APPLY-KEYFRAME-VARS).

(defstruct (registered-property (:conc-name registered-))
  name
  syntax              ; :length :number :integer :percentage :length-percentage
                      ; :angle :color, :universal (*), or :other
  inherits
  initial             ; component values, or NIL
  initial-text)

(defparameter *registered-syntaxes*
  '(("<length>" . :length) ("<number>" . :number) ("<integer>" . :integer)
    ("<percentage>" . :percentage) ("<length-percentage>" . :length-percentage)
    ("<angle>" . :angle) ("<color>" . :color) ("*" . :universal)))

(defun parse-property-rule (rule)
  "The REGISTERED-PROPERTY of the @property RULE, or NIL when it is not valid."
  (let* ((prelude (strip-ws (at-rule-prelude rule)))
         (name (and (ident-p (first prelude)) (null (rest prelude))
                    (string-prefix-p "--" (ident-name (first prelude)))
                    (ident-name (first prelude))))
         syntax inherits (inherits-p nil) initial)
    (when name
      (dolist (decl (at-rule-declarations rule))
        (let ((values (strip-ws (decl-value decl))))
          (cond ((string= (decl-name decl) "syntax")
                 (let ((v (first values)))
                   (setf syntax
                         (and (consp v) (eq (car v) :string) (null (rest values))
                              (let ((text (string-trim " " (cdr v))))
                                (or (cdr (assoc text *registered-syntaxes* :test #'string=))
                                    (and (plusp (length text)) :other)))))))
                ((string= (decl-name decl) "inherits")
                 (cond ((and (ident-is (first values) "true") (null (rest values)))
                        (setf inherits t inherits-p t))
                       ((and (ident-is (first values) "false") (null (rest values)))
                        (setf inherits nil inherits-p t))))
                ((string= (decl-name decl) "initial-value")
                 (setf initial values)))))
      (when (and syntax inherits-p)
        (let ((value (and initial (not (member syntax '(:universal :other)))
                          (let ((*em* 16d0) (*rem* 16d0) (*vw* 0d0) (*vh* 0d0))
                            (registered-typed-value syntax initial)))))
          (cond ((member syntax '(:universal :other))
                 (make-registered-property :name name :syntax syntax :inherits inherits
                                           :initial initial
                                           :initial-text (and initial
                                                              (serialize-component-values
                                                               initial))))
                (value
                 (let ((text (registered-typed-text syntax value)))
                   (make-registered-property :name name :syntax syntax :inherits inherits
                                             :initial (registered-text-values text)
                                             :initial-text text)))
                (t nil)))))))


(defun registered-text-values (text)
  "The component values of TEXT."
  (let ((tokens (tokenize text)))
    (strip-ws (parse-component-values tokens 0 (length tokens)))))

(defun registered-typed-value (syntax values)
  "The computed value of the component VALUES for the type SYNTAX (lengths
in px, angles in deg; a length-percentage as (px . percent)), or NIL."
  (let ((v (and values (null (rest (strip-ws values))) (first (strip-ws values)))))
    (when v
      (case syntax
        (:length (let ((l (parse-length v)))
                   (and l (let ((c (compute-length l))) (and (realp c) (dfloat* c))))))
        ((:number :integer)
         (let ((n (parse-number-value v)))
           (cond ((realp n) (if (eq syntax :integer) (and (integerp n) n) (dfloat* n)))
                 ((calc-p n) (let ((x (eval-calc-tree (calc-tree n) nil)))
                               (and x (if (eq syntax :integer) (round x) x))))
                 (t nil))))
        (:percentage (and (token-percentage-p v) (dfloat* (cdr v))))
        (:length-percentage
         (let ((l (parse-length-percentage v)))
           (cond ((null l) nil)
                 ((pct-p l) (cons 0d0 (dfloat* (pct-value l))))
                 ((calc-p l)
                  (let ((px (eval-calc-tree (calc-tree l) 0d0))
                        (hundred (eval-calc-tree (calc-tree l) 100d0)))
                    (and px hundred (cons px (- hundred px)))))
                 (t (let ((c (compute-length l))) (and (realp c) (cons (dfloat* c) 0d0)))))))
        (:angle (and (token-dimension-p v) (member (keyword-of (cddr v)) *angle-units*)
                     (dim-px (make-dim (cadr v) (keyword-of (cddr v))))))
        (:color (let ((c (parse-color v))) (and (color-p c) c)))
        (t nil)))))

(defun dfloat* (x) (coerce x 'double-float))

(defun registered-typed-text (syntax value)
  "VALUE of the type SYNTAX as getComputedStyle gives it."
  (ecase syntax
    (:length (concat (format-px value) "px"))
    (:number (format-px value))
    (:integer (format nil "~D" value))
    (:percentage (concat (format-px value) "%"))
    (:length-percentage
     (destructuring-bind (px . pct) value
       (cond ((zerop pct) (concat (format-px px) "px"))
             ((zerop px) (concat (format-px pct) "%"))
             (t (format nil "calc(~A% ~A ~Apx)" (format-px pct) (if (minusp px) "-" "+")
                        (format-px (abs px)))))))
    (:angle (concat (format-px value) "deg"))
    (:color (color-string value))))

(defstruct (vars (:constructor make-vars (table parent &optional texts)))
  table                      ; name -> component values, or :invalid
  parent
  texts)                     ; name -> the value as written, or (:var . text)
                             ; when it has var(), or NIL

(defun lookup-var (vars name)
  (loop while vars
        do (multiple-value-bind (value found) (gethash name (vars-table vars))
             (when found (return (if (eq value :invalid) nil value))))
           (setf vars (vars-parent vars))))

;; The environment variables a desktop Chrome defines, all 0px: the safe
;; area of a screen without notches and the virtual keyboard, which is not
;; shown.  (env() of another name, such as titlebar-area-x outside an
;; installed app, takes its fallback.)
(defun zero-env-variable-p (name)
  (member name '("safe-area-inset-top" "safe-area-inset-right"
                 "safe-area-inset-bottom" "safe-area-inset-left"
                 "safe-area-max-inset-top" "safe-area-max-inset-right"
                 "safe-area-max-inset-bottom" "safe-area-max-inset-left"
                 "keyboard-inset-top" "keyboard-inset-right"
                 "keyboard-inset-bottom" "keyboard-inset-left"
                 "keyboard-inset-width" "keyboard-inset-height")
          :test #'string=))

(defun substitute-vars (values vars &optional (depth 0))
  "VALUES with var() replaced; :INVALID when a variable is missing and has
no fallback."
  (when (> depth 40) (return-from substitute-vars :invalid))
  (let ((result '()))
    (dolist (v values (nreverse result))
      (cond
        ((and (fn-p v) (string= (fn-name v) "var"))
         (let* ((args (strip-ws (fn-args v)))
                (name (first args))
                (comma (position #\, args))
                (value (and (ident-p name) (lookup-var vars (ident-name name)))))
           (cond (value
                  (dolist (x value) (push x result)))
                 (comma
                  (let ((fallback (substitute-vars (strip-ws (nthcdr (1+ comma) args))
                                                   vars (1+ depth))))
                    (when (eq fallback :invalid) (return :invalid))
                    (dolist (x fallback) (push x result))))
                 (t (return :invalid)))))
        ((and (fn-p v) (string= (fn-name v) "env"))
         (let* ((args (strip-ws (fn-args v)))
                (name (first args))
                (comma (position #\, args)))
           (cond ((and (ident-p name) (zero-env-variable-p (ident-name name)))
                  (push (cons :dimension (cons 0 "px")) result))
                 (comma
                  (let ((fallback (substitute-vars (strip-ws (nthcdr (1+ comma) args))
                                                   vars (1+ depth))))
                    (when (eq fallback :invalid) (return :invalid))
                    (dolist (x fallback) (push x result))))
                 (t (return :invalid)))))
        ((and (consp v) (member (car v) '(:fn :block))
              (contains-var-p (cddr v)))
         (let ((inner (substitute-vars (cddr v) vars (1+ depth))))
           (when (eq inner :invalid) (return :invalid))
           (push (list* (car v) (cadr v) inner) result)))
        (t (push v result))))))

(defun make-element-vars (declared parent-vars)
  "The custom properties of an element that declares DECLARED, a list of
(name component-values . text-or-nil) in cascade order (later wins)."
  (let ((table (make-hash-table :test 'equal))
        (texts nil)
        (vars nil)
        (resolving '()))
    (dolist (entry declared)
      (let* ((pair (cons (first entry) (second entry)))
             (text (cddr entry))
             (value (strip-ws (cdr pair)))
             (keyword (and value (null (cdr value)) (ident-p (first value))
                           (first value))))
        ;; the CSS-wide keywords: initial is the guaranteed-invalid value,
        ;; inherit and unset take the value of the parent
        (cond ((and keyword (ident-is keyword "initial"))
               (setf (gethash (car pair) table) :invalid))
              ((and keyword (or (ident-is keyword "inherit") (ident-is keyword "unset")))
               (remhash (car pair) table))
              (t (setf (gethash (car pair) table) (cons :raw (cdr pair)))))
        (cond ((and text (not (eq (gethash (car pair) table :none) :none)))
               (unless texts (setf texts (make-hash-table :test 'equal)))
               (setf (gethash (car pair) texts)
                     (if (contains-var-p (cdr pair)) (cons :var text) text)))
              (texts (remhash (car pair) texts)))))
    (setf vars (make-vars table parent-vars texts))
    (labels ((resolve (name)
               (multiple-value-bind (value found) (gethash name table)
                 (cond ((not found) (lookup-var parent-vars name))
                       ((eq value :invalid) nil)
                       ((and (consp value) (eq (car value) :raw))
                        (cond ((member name resolving :test #'string=)
                               (setf (gethash name table) :invalid)
                               nil)
                              ((not (contains-var-p (cdr value)))
                               (setf (gethash name table) (cdr value)))
                              (t
                               (push name resolving)
                               (let ((result (substitute-own (cdr value))))
                                 (pop resolving)
                                 (setf (gethash name table) result)
                                 (if (eq result :invalid) nil result)))))
                       (t value))))
             (substitute-own (values)
               ;; like SUBSTITUTE-VARS, resolving names of this element first
               (let ((result '()))
                 (dolist (v values (nreverse result))
                   (cond
                     ((and (fn-p v) (string= (fn-name v) "var"))
                      (let* ((args (strip-ws (fn-args v)))
                             (name (first args))
                             (comma (position #\, args))
                             (value (and (ident-p name) (resolve (ident-name name)))))
                        (cond (value (dolist (x value) (push x result)))
                              (comma
                               (let ((fallback (substitute-own
                                                (strip-ws (nthcdr (1+ comma) args)))))
                                 (when (eq fallback :invalid) (return :invalid))
                                 (dolist (x fallback) (push x result))))
                              (t (return :invalid)))))
                     ((and (consp v) (member (car v) '(:fn :block))
                           (contains-var-p (cddr v)))
                      (let ((inner (substitute-own (cddr v))))
                        (when (eq inner :invalid) (return :invalid))
                        (push (list* (car v) (cadr v) inner) result)))
                     (t (push v result)))))))
      (dolist (pair declared)
        (resolve (car pair))))
    vars))

;;; Two styles are compared (EQUALP) on each restyle of each element.  Their
;;; custom properties are VARS made again for each element that declares
;;; some, and the elements below share them: EQUALP compared the tables of
;;; all the ancestors again for each element (on a page with a thousand
;;; variables, most of the time of the restyle).  A VARS does not change
;;; once made (MAKE-ELEMENT-VARS), so the answer for a pair is kept.

(defvar *same-vars* '()
  "The pairs of VARS compared last: a list of (a b . same-p).")

(defun same-vars-p (a b)
  "(EQUALP A B) for two values of the custom properties (VARS or NIL)."
  (when (eq a b) (return-from same-vars-p t))
  (unless (and (vars-p a) (vars-p b)) (return-from same-vars-p (equalp a b)))
  (dolist (entry *same-vars*)
    (when (and (eq (car entry) a) (eq (cadr entry) b))
      (return-from same-vars-p (cddr entry))))
  (let ((same (loop for x = a then (vars-parent x)
                    for y = b then (vars-parent y)
                    do (cond ((eq x y) (return t))
                             ((not (and (vars-p x) (vars-p y))) (return (equalp x y)))
                             ((not (and (equalp (vars-table x) (vars-table y))
                                        (equalp (vars-texts x) (vars-texts y))))
                              (return nil))))))
    (push (list* a b same) *same-vars*)
    (when (> (length *same-vars*) 32)
      (setf *same-vars* (subseq *same-vars* 0 16)))
    same))

(defun same-style-p (old new)
  "(EQUALP OLD NEW) for two styles (or NIL)."
  (if (and (simple-vector-p old) (simple-vector-p new))
      (and (= (length old) (length new))
           (dotimes (i (length old) t)
             (let ((a (svref old i)) (b (svref new i)))
               (unless (or (eq a b)
                           (if (vars-p a) (same-vars-p a b) (equalp a b)))
                 (return nil)))))
      (equalp old new)))

(defun style-custom-property (style name)
  "The value (component values) of the custom property NAME, or NIL."
  (lookup-var (style-ref style +custom-properties+) name))

(defun style-custom-property-text (style name)
  "The value of the custom property NAME as written, or NIL when it is not
known (not set, or made with var())."
  (let ((vars (style-ref style +custom-properties+)))
    (loop while vars
          do (multiple-value-bind (value found) (gethash name (vars-table vars))
               (when found
                 (return (and (not (eq value :invalid)) (vars-texts vars)
                              (let ((text (gethash name (vars-texts vars))))
                                (and (stringp text) text))))))
             (setf vars (vars-parent vars)))))
(export '(style-custom-property-text style-custom-property-source-text))

;;; The text of a custom property with var() replaced, as Chrome keeps it
;;; (the container queries' style() compare it): the text as written, with
;;; each var() replaced by the text of the variable or of its fallback.

(defun var-text (vars name &optional (depth 0))
  "The text of the custom property NAME in VARS with var() replaced, NIL
when it is not known, or :INVALID when it has no value."
  (loop while vars
        do (multiple-value-bind (value found) (gethash name (vars-table vars))
             (when found
               (when (eq value :invalid) (return :invalid))
               (let ((text (and (vars-texts vars) (gethash name (vars-texts vars)))))
                 (return (cond ((stringp text) text)
                               ((consp text) (substitute-var-text (cdr text) vars (1+ depth)))
                               (t nil))))))
           (setf vars (vars-parent vars))
        finally (return :invalid)))

(defun substitute-var-text (text vars &optional (depth 0))
  "TEXT, the value of a custom property as written, with its var() replaced
by the text of the variables of VARS (VAR-TEXT), trimmed; NIL when the text
of one is not known (or TEXT has env()), :INVALID when one has no value and
no fallback."
  (when (> depth 40) (return-from substitute-var-text :invalid))
  (multiple-value-bind (tokens positions) (tokenize text :positions t)
    (let ((out (make-string-output-stream))
          (n (length tokens))
          (copied 0)
          (i 0))
      (flet ((closer (start)
               ;; the index of the ) that closes the function at START
               (let ((level 0))
                 (loop for j from start below n
                       for token = (svref tokens j)
                       do (cond ((or (eql token #\() (and (consp token) (eq (car token) :function)))
                                 (incf level))
                                ((eql token #\))
                                 (decf level)
                                 (when (zerop level) (return j))))
                       finally (return n)))))
        (loop while (< i n)
              do (let ((token (svref tokens i)))
                   (if (and (consp token) (eq (car token) :function)
                            (member (ascii-downcase (cdr token)) '("var" "env") :test #'string=))
                       (let* ((close (closer i))
                              (name-index (position :ws tokens :start (1+ i) :end close
                                                               :test-not #'eq))
                              (name (and name-index (svref tokens name-index)))
                              (comma (position #\, tokens :start (1+ i) :end close))
                              (value (and (string= (ascii-downcase (cdr token)) "var")
                                          (consp name) (eq (car name) :ident)
                                          (var-text vars (cdr name) depth))))
                         (when (or (null value) (and (eq value :invalid) (null comma)))
                           (return-from substitute-var-text (or value :invalid)))
                         (write-string text out :start copied :end (svref positions i))
                         (if (eq value :invalid)
                             (let ((fallback (substitute-var-text
                                              (subseq text (svref positions (1+ comma))
                                                      (svref positions close))
                                              vars (1+ depth))))
                               (unless (stringp fallback)
                                 (return-from substitute-var-text fallback))
                               (write-string fallback out))
                             (write-string value out))
                         (setf copied (svref positions (min n (1+ close)))
                               i (1+ close)))
                       (incf i)))))
      (write-string text out :start copied)
      (string-trim '(#\Space #\Tab #\Newline #\Return #\Page)
                   (get-output-stream-string out)))))

(defun style-custom-property-source-text (style name)
  "The text of the custom property NAME of STYLE with var() replaced, as
Chrome keeps it, or NIL when it is not known or it has no value."
  (let ((text (var-text (style-ref style +custom-properties+) name)))
    (and (stringp text) text)))
