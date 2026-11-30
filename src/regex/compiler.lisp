;;;; The compiler: a tree becomes the program of a backtracking machine.
;;;;
;;;; The program is a vector of 32-bit integers: an opcode, then its
;;;; operands.  The machine (matcher.lisp) has a position in the subject,
;;;; registers, and one stack.  Registers 2i and 2i+1 are the start and end
;;;; of group i; the others count the turns of loops and remember positions.
;;;; The stack holds pairs: a choice (a position and the address to resume
;;;; at) or the old value of a register, put back when the machine
;;;; backtracks past it.  Nothing recurses, so no subject is too long for
;;;; the Lisp stack.

(defpackage :clairn/regex/compiler
  (:use :cl :clairn.util)
  (:import-from :clairn/regex/unicode
                #:cset-intersection #:cset-normalize #:cset-single #:cset-union #:syntax-error)
  (:import-from :clairn/regex/parser
                #:parse-pattern)
  (:export #:+op-any+ #:+op-any-back+ #:+op-back-off+ #:+op-backref+ #:+op-bol+
           #:+op-bol-multiline+ #:+op-char+ #:+op-char-back+ #:+op-check+ #:+op-eol+
           #:+op-eol-multiline+ #:+op-fail+ #:+op-goto+ #:+op-greedy-loop+ #:+op-lazy-advance+
           #:+op-lazy-loop+ #:+op-look-begin+ #:+op-look-end+ #:+op-match+
           #:+op-negative-look-begin+ #:+op-negative-look-end+ #:+op-repeat-begin+
           #:+op-repeat-end+ #:+op-reset+ #:+op-save+ #:+op-set+ #:+op-set-back+
           #:+op-set-register+ #:+op-set-u+ #:+op-set-u-back+ #:+op-split+ #:+op-split-jump+
           #:+op-word-boundary+ #:+flag-backward+ #:+flag-icase+ #:+flag-unicode+ #:program
           #:cclass #:cclass-bitmap #:cclass-high #:cclass-ranges #:regex #:regex-p #:regex-source
           #:regex-flags #:regex-group-count #:regex-group-names #:regex-code #:regex-classes
           #:regex-register-count #:regex-unicode #:regex-sticky #:regex-anchored #:regex-prefix
           #:regex-first #:regex-state #:match-state #:make-match-state #:match-state-registers
           #:match-state-stack #:regex-flag-p #:compile-regex))
(in-package :clairn/regex/compiler)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *opcodes*
    ;; name and number of words (NIL: variable)
    '((+op-match+ 1)
      (+op-char+ 2)            ; c
      (+op-char-back+ 2)       ; c
      (+op-set+ 2)             ; class: one code unit
      (+op-set-back+ 2)
      (+op-set-u+ 2)           ; class: one code point
      (+op-set-u-back+ 2)
      (+op-any+ 1)
      (+op-any-back+ 1)
      (+op-split+ 2)           ; address tried later; goes on
      (+op-split-jump+ 2)      ; address tried first; what follows later
      (+op-goto+ 2)
      (+op-save+ 2)            ; register := position
      (+op-reset+ 3)           ; registers [lo, hi) := -1
      (+op-set-register+ 3)    ; register, value
      (+op-check+ 2)           ; fail if register = position (an empty turn)
      (+op-repeat-begin+ 6)    ; counter, min, max, greedy, exit
      (+op-repeat-end+ 5)      ; counter, min, position register or -1, begin
      (+op-backref+ nil)       ; flags, n, group ...
      (+op-bol+ 1) (+op-bol-multiline+ 1) (+op-eol+ 1) (+op-eol-multiline+ 1)
      (+op-word-boundary+ 3)   ; negated, extended
      (+op-look-begin+ 2)      ; register (two of them)
      (+op-look-end+ 2)
      (+op-negative-look-begin+ 3) ; register, address after
      (+op-negative-look-end+ 2)
      (+op-greedy-loop+ 6)     ; class, min, max, register, flags; then +op-back-off+
      (+op-back-off+ 3)        ; register, flags
      (+op-lazy-loop+ 4)       ; class, min, flags; then +op-lazy-advance+
      (+op-lazy-advance+ 3)    ; class, flags
      (+op-fail+ 1)))
  (defconstant +flag-backward+ 1)
  (defconstant +flag-icase+ 2)
  (defconstant +flag-unicode+ 4))

(defmacro define-opcodes ()
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     ,@(loop for (name) in *opcodes*
             for i from 0
             collect `(defconstant ,name ,i))))
(define-opcodes)

(deftype program () '(simple-array (signed-byte 32) (*)))

;;; ---- classes of the machine

(defstruct (cclass (:constructor %make-cclass))
  (bitmap (make-array 256 :element-type 'bit :initial-element 0)
   :type (simple-bit-vector 256))
  ;; the members from 256 up: 0 none below #x10000, 1 all below #x10000,
  ;; 2 look in RANGES
  (high 0 :type fixnum)
  ;; lo, hi, lo, hi ... of the members from 256 up, sorted
  (ranges (make-array 0 :element-type '(signed-byte 32)) :type program))

(defun make-cclass (cset)
  (let ((class (%make-cclass))
        (high (cset-intersection cset '((256 . #x10FFFF)))))
    (dolist (r cset)
      (loop for c from (car r) to (min 255 (cdr r))
            do (setf (sbit (cclass-bitmap class) c) 1)))
    (let ((v (make-array (* 2 (length high)) :element-type '(signed-byte 32)))
          (i 0))
      (dolist (r high)
        (setf (aref v i) (car r) (aref v (1+ i)) (cdr r))
        (incf i 2))
      (setf (cclass-ranges class) v))
    (setf (cclass-high class)
          (cond ((null (cset-intersection high '((256 . #xFFFF)))) 0)
                ((and (= (caar high) 256) (>= (cdar high) #xFFFF)) 1)
                (t 2)))
    class))

;;; ---- facts about trees

(defun node-nullable-p (node)
  "True unless NODE always consumes a character."
  (ecase (car node)
    ((:empty :backref :bol :eol :wordb :look) t)
    ((:char :set) nil)
    (:seq (every #'node-nullable-p (cdr node)))
    (:alt (some #'node-nullable-p (cdr node)))
    (:group (node-nullable-p (third node)))
    (:repeat (or (zerop (second node)) (node-nullable-p (fifth node))))))

(defun node-always-empty-p (node)
  "True when NODE can only match the empty string."
  (case (car node)
    ((:empty :bol :eol :wordb :look) t)
    ((:seq :alt) (every #'node-always-empty-p (cdr node)))
    (:group (node-always-empty-p (third node)))
    (:repeat (or (eql (third node) 0) (node-always-empty-p (fifth node))))
    (t nil)))

(defun cset-needs-code-points-p (cset)
  "True when a member of CSET is a surrogate or outside the BMP."
  (some (lambda (r) (>= (cdr r) #xD800)) (cset-intersection cset '((#xD800 . #xDFFF) (#x10000 . #x10FFFF)))))

(defun cset-code-units (cset)
  "The code units that can begin a member of CSET (a set of code points)."
  (let ((astral (cset-intersection cset '((#x10000 . #x10FFFF)))))
    (if (null astral)
        cset
        (cset-union (cset-intersection cset '((0 . #xFFFF)))
                    (cset-normalize
                     (mapcar (lambda (r)
                               (cons (+ #xD800 (ash (- (car r) #x10000) -10))
                                     (+ #xD800 (ash (- (cdr r) #x10000) -10))))
                             astral))))))

(defun node-first (node)
  "The characters a match of NODE can begin with, and whether it can be
empty.  The set is of code points; it may hold too much."
  (ecase (car node)
    ((:empty :bol :eol :wordb :look) (values nil t))
    (:backref (values (list (cons 0 #x10FFFF)) t))
    (:char (values (cset-single (second node)) nil))
    (:set (values (second node) nil))
    (:seq
     (let ((cs '()))
       (dolist (x (cdr node) (values cs t))
         (multiple-value-bind (first nullable) (node-first x)
           (setf cs (cset-union cs first))
           (unless nullable (return (values cs nil)))))))
    (:alt
     (let ((cs '()) (any nil))
       (dolist (x (cdr node))
         (multiple-value-bind (first nullable) (node-first x)
           (setf cs (cset-union cs first))
           (when nullable (setf any t))))
       (values cs any)))
    (:group (node-first (third node)))
    (:repeat
     (if (eql (third node) 0)
         (values nil t)
         (multiple-value-bind (first nullable) (node-first (fifth node))
           (values first (or nullable (zerop (second node)))))))))

(defun node-anchored-p (node)
  "True when a match of NODE can only begin at index 0."
  (case (car node)
    (:bol (not (second node)))
    (:seq (and (cdr node) (node-anchored-p (second node))))
    (:alt (every #'node-anchored-p (cdr node)))
    (:group (node-anchored-p (third node)))
    (t nil)))

(defun node-literal-prefix (node unicode)
  "The code units every match of NODE begins with, as a string."
  (let ((out (make-buffer)))
    (labels ((walk (node)
               ;; true when NODE was all literal, so that the prefix goes on
               (case (car node)
                 (:empty t)
                 (:char
                  (let ((c (second node)))
                    (cond ((>= c #x10000)
                           (let ((v (- c #x10000)))
                             (buffer-push (code-char (+ #xD800 (ash v -10))) out)
                             (buffer-push (code-char (+ #xDC00 (logand v #x3FF))) out))
                           t)
                          ((and unicode (<= #xD800 c #xDFFF)) nil)
                          (t (buffer-push (code-char c) out) t))))
                 (:seq (every #'walk (cdr node)))
                 (:group (walk (third node)))
                 (t nil))))
      (walk node))
    (buffer-string out)))

;;; ---- the regex object

(defstruct (regex (:constructor %make-regex) (:copier nil))
  (source "" :type string)
  (flags "" :type string)
  (group-count 0 :type fixnum)
  (group-names '() :type list)
  (code (make-array 0 :element-type '(signed-byte 32)) :type program)
  (classes #() :type simple-vector)
  (register-count 0 :type fixnum)
  (unicode nil)
  (sticky nil)
  (anchored nil)                        ; matches only at index 0
  (prefix nil)                          ; a literal every match begins with, or NIL
  (first nil)                           ; cclass of the first code unit, or NIL
  ;; the registers and the stack of the last match, used again
  (state nil))

(defstruct (match-state (:constructor make-match-state (registers stack)))
  (registers nil :type program)
  (stack nil :type program))

(defmethod print-object ((regex regex) stream)
  (print-unreadable-object (regex stream :type t)
    (format stream "/~A/~A" (regex-source regex) (regex-flags regex))))

(defun regex-flag-p (regex char)
  (and (find char (regex-flags regex)) t))

;;; ---- code generation

(defun compile-tree (tree group-count unicode)
  "The program, the classes and the number of registers for TREE."
  (let ((out (make-array 64 :element-type 'fixnum :adjustable t :fill-pointer 0))
        (classes (make-array 8 :adjustable t :fill-pointer 0))
        (class-table (make-hash-table :test 'equal))
        (registers (* 2 (1+ group-count))))
    (labels
        ((emit (&rest words)
           (dolist (w words) (vector-push-extend w out)))
         (here () (fill-pointer out))
         (hole ()
           ;; emit a word to fill in later; its index
           (vector-push-extend 0 out)
           (1- (fill-pointer out)))
         (patch (index) (setf (aref out index) (here)))
         (new-register (&optional (count 1))
           (prog1 registers (incf registers count)))
         (class-index (cset)
           (or (gethash cset class-table)
               (setf (gethash cset class-table)
                     (vector-push-extend (make-cclass cset) classes))))
         (code-points-p (cset)
           (and unicode (cset-needs-code-points-p cset)))
         (emit-char (c backward)
           (cond ((and unicode (>= c #x10000))
                  (let* ((v (- c #x10000))
                         (hi (+ #xD800 (ash v -10)))
                         (lo (+ #xDC00 (logand v #x3FF))))
                    (if backward
                        (emit +op-char-back+ lo +op-char-back+ hi)
                        (emit +op-char+ hi +op-char+ lo))))
                 ((and unicode (<= #xD800 c #xDFFF))
                  (emit-set (cset-single c) backward))
                 (t (emit (if backward +op-char-back+ +op-char+) c))))
         (emit-set (cset backward)
           (cond ((null cset) (emit +op-fail+))
                 ((code-points-p cset)
                  (emit (if backward +op-set-u-back+ +op-set-u+) (class-index cset)))
                 ((and (not unicode) (equal cset '((0 . #xFFFF))))
                  (emit (if backward +op-any-back+ +op-any+)))
                 (t (emit (if backward +op-set-back+ +op-set+) (class-index cset)))))
         (single-cset (node)
           ;; the set of NODE when it matches exactly one character
           (case (car node)
             (:char (cset-single (second node)))
             (:set (second node))
             (t nil)))
         (emit-reset (first-group last-group)
           (when (<= first-group last-group)
             (emit +op-reset+ (* 2 first-group) (* 2 (1+ last-group)))))
         (emit-repeat (node backward)
           (destructuring-bind (min max greedy body first-group last-group) (cdr node)
             (let ((cset (single-cset body))
                   (flags (if backward +flag-backward+ 0)))
               (cond
                 ((eql max 0))
                 ((node-always-empty-p body)
                  ;; a turn that matches nothing counts only while it must
                  (when (> min 0) (gen body backward)))
                 ((and (eql min 1) (eql max 1)) (gen body backward))
                 ((and cset greedy)
                  (when (code-points-p cset) (incf flags +flag-unicode+))
                  (emit +op-greedy-loop+ (class-index cset) min max (new-register) flags)
                  (emit +op-back-off+ (aref out (- (here) 2)) flags))
                 ((and cset (eql max -1))
                  (when (code-points-p cset) (incf flags +flag-unicode+))
                  (emit +op-lazy-loop+ (class-index cset) min flags)
                  (emit +op-lazy-advance+ (class-index cset) flags))
                 (t
                  (let* ((nullable (node-nullable-p body))
                         (position (and nullable (new-register))))
                    (flet ((turn ()
                             (emit-reset first-group last-group)
                             (when position (emit +op-save+ position))
                             (gen body backward)))
                      (cond
                        ((and (eql min 0) (eql max 1))
                         (let (exit)
                           (cond (greedy
                                  (emit +op-split+) (setf exit (hole)))
                                 (t
                                  (emit +op-split+ (+ (here) 4))
                                  (emit +op-goto+) (setf exit (hole))))
                           (turn)
                           (when position (emit +op-check+ position))
                           (patch exit)))
                        ((and (eql min 0) (eql max -1))
                         (let ((begin (here)) exit)
                           (cond (greedy
                                  (emit +op-split+) (setf exit (hole)))
                                 (t
                                  (emit +op-split+ (+ (here) 4))
                                  (emit +op-goto+) (setf exit (hole))))
                           (turn)
                           (when position (emit +op-check+ position))
                           (emit +op-goto+ begin)
                           (patch exit)))
                        ((and (eql min 1) (eql max -1) (not nullable))
                         (let ((begin (here)))
                           (turn)
                           (emit (if greedy +op-split-jump+ +op-split+) begin)))
                        (t
                         (let ((counter (new-register)) begin exit)
                           (emit +op-set-register+ counter 0)
                           (setf begin (here))
                           (emit +op-repeat-begin+ counter min max (if greedy 1 0))
                           (setf exit (hole))
                           (turn)
                           (emit +op-repeat-end+ counter min (or position -1) begin)
                           (patch exit)))))))))))
         (gen (node backward)
           (ecase (car node)
             (:empty)
             (:char (emit-char (second node) backward))
             (:set (emit-set (second node) backward))
             (:seq
              (dolist (x (if backward (reverse (cdr node)) (cdr node)))
                (gen x backward)))
             (:alt
              (let ((exits '()))
                (loop for (x . more) on (cdr node)
                      do (cond (more
                                (emit +op-split+)
                                (let ((next (hole)))
                                  (gen x backward)
                                  (emit +op-goto+)
                                  (push (hole) exits)
                                  (patch next)))
                               (t (gen x backward))))
                (dolist (e exits) (patch e))))
             (:group
              (let ((start (* 2 (second node))))
                (emit +op-save+ (if backward (1+ start) start))
                (gen (third node) backward)
                (emit +op-save+ (if backward start (1+ start)))))
             (:backref
              (let ((groups (second node)))
                (emit +op-backref+
                      (+ (if backward +flag-backward+ 0)
                         (if (third node) +flag-icase+ 0)
                         (if unicode +flag-unicode+ 0))
                      (length groups))
                (dolist (g groups) (emit g))))
             (:bol (emit (if (second node) +op-bol-multiline+ +op-bol+)))
             (:eol (emit (if (second node) +op-eol-multiline+ +op-eol+)))
             (:wordb (emit +op-word-boundary+
                           (if (second node) 1 0) (if (third node) 1 0)))
             (:look
              (destructuring-bind (direction negated body) (cdr node)
                (let ((register (new-register 2))
                      (backward (eq direction :behind)))
                  (cond (negated
                         (emit +op-negative-look-begin+ register)
                         (let ((after (hole)))
                           (gen body backward)
                           (emit +op-negative-look-end+ register)
                           (patch after)))
                        (t
                         (emit +op-look-begin+ register)
                         (gen body backward)
                         (emit +op-look-end+ register))))))
             (:repeat (emit-repeat node backward)))))
      (emit +op-save+ 0)
      (gen tree nil)
      (emit +op-save+ 1)
      (emit +op-match+)
      (values (coerce out 'program)
              (coerce classes 'simple-vector)
              registers))))

(defun parse-flags (flags)
  (let ((seen '()))
    (loop for c across flags
          do (when (or (not (find c "dgimsuvy")) (member c seen))
               (syntax-error "Invalid flags supplied to RegExp constructor '~A'" flags))
             (push c seen))
    (when (and (member #\u seen) (member #\v seen))
      (syntax-error "Invalid flags supplied to RegExp constructor '~A'" flags))
    seen))

(defun compile-regex (pattern flags)
  "Compile the ECMAScript regular expression PATTERN (a string of UTF-16
code units) with FLAGS (a string).  Signals REGEX-SYNTAX-ERROR."
  (let* ((flag-list (parse-flags flags))
         (unicode (and (or (member #\u flag-list) (member #\v flag-list)) t)))
    (multiple-value-bind (tree group-count names)
        (parse-pattern pattern
                       :unicode (and (member #\u flag-list) t)
                       :unicode-sets (and (member #\v flag-list) t)
                       :ignore-case (and (member #\i flag-list) t)
                       :multiline (and (member #\m flag-list) t)
                       :dot-all (and (member #\s flag-list) t))
      (multiple-value-bind (code classes registers)
          (compile-tree tree group-count unicode)
        (let ((prefix (node-literal-prefix tree unicode))
              (first nil))
          (multiple-value-bind (cset nullable) (node-first tree)
            (unless nullable
              (let ((units (cset-intersection (cset-code-units cset) '((0 . #xFFFF)))))
                (unless (equal units '((0 . #xFFFF)))
                  (setf first (make-cclass units))))))
          (%make-regex :source (copy-seq pattern)
                       :flags (copy-seq flags)
                       :group-count group-count
                       :group-names names
                       :code code
                       :classes classes
                       :register-count registers
                       :unicode unicode
                       :sticky (and (member #\y flag-list) t)
                       :anchored (node-anchored-p tree)
                       :prefix (and (plusp (length prefix)) prefix)
                       :first first))))))
