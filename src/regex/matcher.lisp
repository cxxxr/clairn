;;;; The backtracking machine and the search.  See compiler.lisp for the
;;;; program it runs.

(defpackage :clairn/regex/matcher
  (:use :cl :clairn/util)
  (:import-from :clairn/regex/unicode
                #:canonicalize #:regex-backtrack-limit-exceeded)
  (:import-from :clairn/regex/compiler
                #:+op-any+ #:+op-any-back+ #:+op-back-off+ #:+op-backref+ #:+op-bol+
                #:+op-bol-multiline+ #:+op-char+ #:+op-char-back+ #:+op-check+ #:+op-eol+
                #:+op-eol-multiline+ #:+op-fail+ #:+op-goto+ #:+op-greedy-loop+ #:+op-lazy-advance+
                #:+op-lazy-loop+ #:+op-look-begin+ #:+op-look-end+ #:+op-match+
                #:+op-negative-look-begin+ #:+op-negative-look-end+ #:+op-repeat-begin+
                #:+op-repeat-end+ #:+op-reset+ #:+op-save+ #:+op-set+ #:+op-set-back+
                #:+op-set-register+ #:+op-set-u+ #:+op-set-u-back+ #:+op-split+ #:+op-split-jump+
                #:+op-word-boundary+ #:+flag-backward+ #:+flag-icase+ #:+flag-unicode+ #:program
                #:cclass #:cclass-bitmap #:cclass-high #:cclass-ranges #:regex #:regex-code
                #:regex-classes #:regex-register-count #:regex-unicode #:regex-sticky
                #:regex-anchored #:regex-prefix #:regex-first #:regex-state #:regex-group-count
                #:match-state #:make-match-state #:match-state-registers #:match-state-stack)
  (:export #:*backtrack-limit* #:regex-match))
(in-package :clairn/regex/matcher)

(defvar *backtrack-limit* 16000000
  "The most entries (pairs of words) the backtracking stack may hold.  A
match that needs more signals REGEX-BACKTRACK-LIMIT-EXCEEDED.")

(deftype subject () '(simple-array character (*)))

(defmacro op-case (key &body clauses)
  "CASE on opcodes (the names of constants), as a binary search."
  (let* ((sorted (sort (mapcar (lambda (clause)
                                 (cons (symbol-value (car clause)) (cdr clause)))
                               clauses)
                       #'< :key #'car))
         (v (coerce sorted 'vector)))
    (labels ((build (lo hi)
               (if (= lo hi)
                   `(progn ,@(cdr (aref v lo)))
                   (let ((mid (floor (+ lo hi) 2)))
                     `(if (< ,key ,(car (aref v (1+ mid))))
                          ,(build lo mid)
                          ,(build (1+ mid) hi))))))
      (build 0 (1- (length v))))))

(declaim (inline class-has-unit-p word-code-p))
(defun class-has-unit-p (class c)
  "True when the code unit C is in CLASS."
  (declare (type cclass class) (fixnum c)
           (optimize (speed 3) (safety 0)))
  (if (< c 256)
      (= 1 (sbit (cclass-bitmap class) c))
      (let ((high (cclass-high class)))
        (cond ((= high 0) nil)
              ((= high 1) t)
              (t (ranges-member-p (cclass-ranges class) c))))))

(defun ranges-member-p (ranges c)
  (declare (type program ranges) (fixnum c)
           (optimize (speed 3) (safety 0)))
  (let ((lo 0) (hi (1- (ash (length ranges) -1))))
    (declare (fixnum lo hi))
    (loop
      (when (> lo hi) (return nil))
      (let ((mid (ash (+ lo hi) -1)))
        (declare (fixnum mid))
        (cond ((< c (aref ranges (* 2 mid))) (setq hi (1- mid)))
              ((> c (aref ranges (1+ (* 2 mid)))) (setq lo (1+ mid)))
              (t (return t)))))))

(declaim (inline class-has-code-point-p))
(defun class-has-code-point-p (class c)
  (declare (type cclass class) (fixnum c)
           (optimize (speed 3) (safety 0)))
  (if (< c #x10000)
      (class-has-unit-p class c)
      (ranges-member-p (cclass-ranges class) c)))

(defun word-code-p (c extended)
  (declare (fixnum c))
  (or (<= 97 c 122) (<= 65 c 90) (<= 48 c 57) (= c 95)
      (and extended (or (= c #x17F) (= c #x212A)))))

(defun grow-stack (stack)
  (declare (type program stack))
  (let ((size (length stack)))
    (when (>= size (* 2 *backtrack-limit*))
      (error 'regex-backtrack-limit-exceeded
             :message "Regular expression too complex: backtracking limit exceeded"))
    (let ((new (make-array (min (* 2 size) (* 2 *backtrack-limit*))
                           :element-type '(signed-byte 32))))
      (replace new stack)
      new)))

(defmacro unit (index)
  `(char-code (schar str ,index)))

(defmacro with-code-point-forward ((c width index &key else) &body body)
  "Bind C and WIDTH to the code point at INDEX (below LEN) and its length.
Between the two halves of a surrogate pair there is no code point: ELSE.
\(V8 looks for a match at every code unit, also with u, and lets nothing
but an assertion match there.)"
  `(let ((,c (unit ,index)) (,width 1))
     (declare (fixnum ,c ,width))
     (cond ((<= #xD800 ,c #xDBFF)
            (when (< (1+ ,index) len)
              (let ((d (unit (1+ ,index))))
                (declare (fixnum d))
                (when (<= #xDC00 d #xDFFF)
                  (setq ,c (+ #x10000 (ash (- ,c #xD800) 10) (- d #xDC00))
                        ,width 2)))))
           ((and (<= #xDC00 ,c #xDFFF) (> ,index 0)
                 (<= #xD800 (unit (1- ,index)) #xDBFF))
            ,else))
     ,@body))

(defmacro with-code-point-backward ((c width index &key else) &body body)
  "Bind C and WIDTH to the code point that ends at INDEX (above 0)."
  `(let ((,c (unit (1- ,index))) (,width 1))
     (declare (fixnum ,c ,width))
     (cond ((<= #xDC00 ,c #xDFFF)
            (when (> ,index 1)
              (let ((d (unit (- ,index 2))))
                (declare (fixnum d))
                (when (<= #xD800 d #xDBFF)
                  (setq ,c (+ #x10000 (ash (- d #xD800) 10) (- ,c #xDC00))
                        ,width 2)))))
           ((and (<= #xD800 ,c #xDBFF) (< ,index len)
                 (<= #xDC00 (unit ,index) #xDFFF))
            ,else))
     ,@body))

(defun run-program (regex str start state)
  "Run the program of REGEX on STR from START.  True when it matches; the
registers of STATE then hold the groups.  The registers of the groups must
be -1 and are left so when there is no match."
  (declare (type regex regex) (type subject str) (fixnum start)
           (type match-state state)
           (optimize (speed 3) (safety 0) (debug 0)))
  (let* ((code (regex-code regex))
         (classes (regex-classes regex))
         (regs (match-state-registers state))
         (stack (match-state-stack state))
         (stack-size (length stack))
         (len (length str))
         (pc 0) (pos start) (sp 0) (op 0))
    (declare (type program code stack regs) (type simple-vector classes)
             (fixnum stack-size len pc pos sp op))
    (macrolet ((arg (k) `(aref code (+ pc ,k)))
               (push2 (a b)
                 `(progn
                    (when (>= (+ sp 2) stack-size)
                      (setq stack (grow-stack stack)
                            stack-size (length stack))
                      (setf (match-state-stack state) stack))
                    (setf (aref stack sp) ,a
                          (aref stack (1+ sp)) ,b)
                    (setq sp (+ sp 2))))
               (set-register (register value)
                 `(let ((r ,register))
                    (declare (fixnum r))
                    (push2 (aref regs r) (- -1 r))
                    (setf (aref regs r) ,value)))
               (next (k) `(progn (setq pc (+ pc ,k)) (go dispatch)))
               (fail () `(go backtrack))
               (the-class (k) `(the cclass (svref classes (arg ,k)))))
      (prog ()
       dispatch
         (setq op (aref code pc))
         (op-case op
           (+op-char+
            (if (and (< pos len) (= (unit pos) (arg 1)))
                (progn (setq pos (1+ pos)) (next 2))
                (fail)))
           (+op-char-back+
            (if (and (> pos 0) (= (unit (1- pos)) (arg 1)))
                (progn (setq pos (1- pos)) (next 2))
                (fail)))
           (+op-set+
            (if (and (< pos len) (class-has-unit-p (the-class 1) (unit pos)))
                (progn (setq pos (1+ pos)) (next 2))
                (fail)))
           (+op-set-back+
            (if (and (> pos 0) (class-has-unit-p (the-class 1) (unit (1- pos))))
                (progn (setq pos (1- pos)) (next 2))
                (fail)))
           (+op-set-u+
            (if (< pos len)
                (with-code-point-forward (c w pos :else (fail))
                  (if (class-has-code-point-p (the-class 1) c)
                      (progn (setq pos (+ pos w)) (next 2))
                      (fail)))
                (fail)))
           (+op-set-u-back+
            (if (> pos 0)
                (with-code-point-backward (c w pos :else (fail))
                  (if (class-has-code-point-p (the-class 1) c)
                      (progn (setq pos (- pos w)) (next 2))
                      (fail)))
                (fail)))
           (+op-any+
            (if (< pos len) (progn (setq pos (1+ pos)) (next 1)) (fail)))
           (+op-any-back+
            (if (> pos 0) (progn (setq pos (1- pos)) (next 1)) (fail)))
           (+op-split+
            (push2 pos (arg 1))
            (next 2))
           (+op-split-jump+
            (push2 pos (+ pc 2))
            (setq pc (arg 1))
            (go dispatch))
           (+op-goto+
            (setq pc (arg 1))
            (go dispatch))
           (+op-save+
            (set-register (arg 1) pos)
            (next 2))
           (+op-reset+
            (let ((hi (arg 2)))
              (declare (fixnum hi))
              (do ((r (arg 1) (1+ r)))
                  ((>= r hi))
                (declare (fixnum r))
                (unless (= (aref regs r) -1)
                  (push2 (aref regs r) (- -1 r))
                  (setf (aref regs r) -1))))
            (next 3))
           (+op-set-register+
            (set-register (arg 1) (arg 2))
            (next 3))
           (+op-check+
            (if (= (aref regs (arg 1)) pos) (fail) (next 2)))
           (+op-repeat-begin+
            ;; counter, min, max, greedy, exit
            (let ((count (aref regs (arg 1))) (max (arg 3)))
              (declare (fixnum count max))
              (cond ((< count (arg 2)) (next 6))
                    ((and (>= max 0) (>= count max))
                     (setq pc (arg 5))
                     (go dispatch))
                    ((/= (arg 4) 0)
                     (push2 pos (arg 5))
                     (next 6))
                    (t
                     (push2 pos (+ pc 6))
                     (setq pc (arg 5))
                     (go dispatch)))))
           (+op-repeat-end+
            ;; counter, min, position register or -1, begin
            (let ((count (aref regs (arg 1))) (register (arg 3)))
              (declare (fixnum count register))
              (when (and (>= register 0) (>= count (arg 2))
                         (= (aref regs register) pos))
                (fail))
              (set-register (arg 1) (1+ count))
              (setq pc (arg 4))
              (go dispatch)))
           (+op-backref+
            ;; flags, n, group ...
            (let ((flags (arg 1)) (n (arg 2)) (from -1) (to -1))
              (declare (fixnum flags n from to))
              (dotimes (i n)
                (let ((g (arg (+ 3 i))))
                  (declare (fixnum g))
                  (when (and (>= (aref regs (* 2 g)) 0) (>= (aref regs (1+ (* 2 g))) 0))
                    (setq from (aref regs (* 2 g)) to (aref regs (1+ (* 2 g))))
                    (return))))
              (when (>= from 0)
                (let* ((size (- to from))
                       (at (if (logtest flags +flag-backward+) (- pos size) pos)))
                  (declare (fixnum size at))
                  (when (or (< at 0) (> (+ at size) len)) (fail))
                  ;; with u or v the text matched is whole code points
                  (when (and (logtest flags +flag-unicode+) (> size 0))
                    (if (logtest flags +flag-backward+)
                        (when (and (> at 0)
                                   (<= #xDC00 (unit at) #xDFFF)
                                   (<= #xD800 (unit (1- at)) #xDBFF))
                          (fail))
                        (when (and (< (+ at size) len)
                                   (<= #xDC00 (unit (+ at size)) #xDFFF)
                                   (<= #xD800 (unit (+ at size -1)) #xDBFF))
                          (fail))))
                  (if (logtest flags +flag-icase+)
                      (unless (same-ignoring-case-p str from at size
                                                    (logtest flags +flag-unicode+))
                        (fail))
                      (dotimes (i size)
                        (unless (= (unit (+ from i)) (unit (+ at i))) (fail))))
                  (setq pos (if (logtest flags +flag-backward+) at (+ at size)))))
              (next (+ 3 n))))
           (+op-bol+
            (if (= pos 0) (next 1) (fail)))
           (+op-bol-multiline+
            (if (or (= pos 0)
                    (let ((c (unit (1- pos))))
                      (or (= c 10) (= c 13) (= c #x2028) (= c #x2029))))
                (next 1)
                (fail)))
           (+op-eol+
            (if (= pos len) (next 1) (fail)))
           (+op-eol-multiline+
            (if (or (= pos len)
                    (let ((c (unit pos)))
                      (or (= c 10) (= c 13) (= c #x2028) (= c #x2029))))
                (next 1)
                (fail)))
           (+op-word-boundary+
            ;; negated, extended
            (let* ((extended (/= (arg 2) 0))
                   (a (and (> pos 0) (word-code-p (unit (1- pos)) extended)))
                   (b (and (< pos len) (word-code-p (unit pos) extended))))
              (if (eq (if a (not b) b) (= (arg 1) 0))
                  (next 3)
                  (fail))))
           (+op-look-begin+
            (let ((r (arg 1)))
              (declare (fixnum r))
              (setf (aref regs r) sp
                    (aref regs (1+ r)) pos))
            (next 2))
           (+op-look-end+
            ;; drop the choices made inside; keep the old values of registers
            (let* ((r (arg 1)) (from (aref regs r)) (to from))
              (declare (fixnum r from to))
              (setq pos (aref regs (1+ r)))
              (do ((i from (+ i 2)))
                  ((>= i sp))
                (declare (fixnum i))
                (when (< (aref stack (1+ i)) 0)
                  (setf (aref stack to) (aref stack i)
                        (aref stack (1+ to)) (aref stack (1+ i)))
                  (setq to (+ to 2))))
              (setq sp to)
              (setf (aref regs r) -1
                    (aref regs (1+ r)) -1))
            (next 2))
           (+op-negative-look-begin+
            (push2 pos (arg 2))
            (setf (aref regs (arg 1)) sp)
            (next 3))
           (+op-negative-look-end+
            ;; the inside matched: undo it and fail
            (let* ((r (arg 1)) (bottom (aref regs r)))
              (declare (fixnum r bottom))
              (loop
                (when (<= sp bottom) (return))
                (setq sp (- sp 2))
                (let ((b (aref stack (1+ sp))))
                  (declare (fixnum b))
                  (when (< b 0)
                    (setf (aref regs (- -1 b)) (aref stack sp)))))
              (setf (aref regs r) -1)
              (setq sp (- sp 2)))
            (fail))
           (+op-greedy-loop+
            ;; class, min, max, register, flags; +op-back-off+ follows
            (let ((class (the-class 1)) (min (arg 2)) (max (arg 3))
                  (flags (arg 5)) (p pos) (low pos))
              (declare (fixnum min max flags p low))
              (cond
                ((= flags 0)
                 (let ((limit (if (or (< max 0) (> max (- len pos))) len (+ pos max))))
                   (declare (fixnum limit))
                   (loop
                     (unless (and (< p limit) (class-has-unit-p class (unit p)))
                       (return))
                     (setq p (1+ p)))
                   (when (< (- p pos) min) (fail))
                   (setq low (+ pos min))))
                ((= flags +flag-backward+)
                 (let ((limit (if (or (< max 0) (> max pos)) 0 (- pos max))))
                   (declare (fixnum limit))
                   (loop
                     (unless (and (> p limit) (class-has-unit-p class (unit (1- p))))
                       (return))
                     (setq p (1- p)))
                   (when (< (- pos p) min) (fail))
                   (setq low (- pos min))))
                ((= flags +flag-unicode+)
                 (let ((count 0))
                   (declare (fixnum count))
                   (when (= min 0) (setq low pos))
                   (loop
                     (unless (and (< p len) (or (< max 0) (< count max))) (return))
                     (with-code-point-forward (c w p :else (return))
                       (unless (class-has-code-point-p class c) (return))
                       (setq p (+ p w)))
                     (setq count (1+ count))
                     (when (= count min) (setq low p)))
                   (when (< count min) (fail))))
                (t
                 (let ((count 0))
                   (declare (fixnum count))
                   (loop
                     (unless (and (> p 0) (or (< max 0) (< count max))) (return))
                     (with-code-point-backward (c w p :else (return))
                       (unless (class-has-code-point-p class c) (return))
                       (setq p (- p w)))
                     (setq count (1+ count))
                     (when (= count min) (setq low p)))
                   (when (< count min) (fail)))))
              (unless (= p low)
                (set-register (arg 4) low)
                (push2 p (+ pc 6)))
              (setq pos p)
              (next 9)))
           (+op-back-off+
            ;; register, flags: give back one character
            (let ((low (aref regs (arg 1))) (flags (arg 2)))
              (declare (fixnum low flags))
              (cond ((logtest flags +flag-backward+)
                     (if (and (logtest flags +flag-unicode+)
                              (< (1+ pos) low)
                              (<= #xD800 (unit pos) #xDBFF)
                              (<= #xDC00 (unit (1+ pos)) #xDFFF))
                         (setq pos (+ pos 2))
                         (setq pos (1+ pos)))
                     (when (< pos low) (push2 pos pc)))
                    (t
                     (if (and (logtest flags +flag-unicode+)
                              (> (1- pos) low)
                              (<= #xDC00 (unit (1- pos)) #xDFFF)
                              (<= #xD800 (unit (- pos 2)) #xDBFF))
                         (setq pos (- pos 2))
                         (setq pos (1- pos)))
                     (when (> pos low) (push2 pos pc)))))
            (next 3))
           (+op-lazy-loop+
            ;; class, min, flags; +op-lazy-advance+ follows
            (let ((class (the-class 1)) (min (arg 2)) (flags (arg 3)))
              (declare (fixnum min flags))
              (dotimes (i min)
                (cond
                  ((= flags 0)
                   (if (and (< pos len) (class-has-unit-p class (unit pos)))
                       (setq pos (1+ pos))
                       (fail)))
                  ((= flags +flag-backward+)
                   (if (and (> pos 0) (class-has-unit-p class (unit (1- pos))))
                       (setq pos (1- pos))
                       (fail)))
                  ((= flags +flag-unicode+)
                   (if (< pos len)
                       (with-code-point-forward (c w pos :else (fail))
                         (if (class-has-code-point-p class c)
                             (setq pos (+ pos w))
                             (fail)))
                       (fail)))
                  (t
                   (if (> pos 0)
                       (with-code-point-backward (c w pos :else (fail))
                         (if (class-has-code-point-p class c)
                             (setq pos (- pos w))
                             (fail)))
                       (fail)))))
              (push2 pos (+ pc 4))
              (next 7)))
           (+op-lazy-advance+
            ;; class, flags: take one more character
            (let ((class (the-class 1)) (flags (arg 2)))
              (declare (fixnum flags))
              (cond
                ((= flags 0)
                 (if (and (< pos len) (class-has-unit-p class (unit pos)))
                     (setq pos (1+ pos))
                     (fail)))
                ((= flags +flag-backward+)
                 (if (and (> pos 0) (class-has-unit-p class (unit (1- pos))))
                     (setq pos (1- pos))
                     (fail)))
                ((= flags +flag-unicode+)
                 (if (< pos len)
                     (with-code-point-forward (c w pos :else (fail))
                       (if (class-has-code-point-p class c)
                           (setq pos (+ pos w))
                           (fail)))
                     (fail)))
                (t
                 (if (> pos 0)
                     (with-code-point-backward (c w pos :else (fail))
                       (if (class-has-code-point-p class c)
                           (setq pos (- pos w))
                           (fail)))
                     (fail))))
              (push2 pos pc)
              (next 3)))
           (+op-fail+ (fail))
           (+op-match+
            ;; leave the registers of the groups; forget the rest
            (return t)))
       backtrack
         (when (= sp 0) (return nil))
         (setq sp (- sp 2))
         (let ((b (aref stack (1+ sp))))
           (declare (fixnum b))
           (cond ((>= b 0)
                  (setq pc b pos (aref stack sp))
                  (go dispatch))
                 (t
                  (setf (aref regs (- -1 b)) (aref stack sp))
                  (go backtrack))))))))

(defun same-ignoring-case-p (str from at size unicode)
  "True when the SIZE code units of STR at FROM and at AT are equal but for
case."
  (declare (type subject str) (fixnum from at size))
  (let ((len (length str)))
    (declare (ignorable len))
    (if unicode
        (let ((i 0))
          (loop
            (when (>= i size) (return t))
            (let* ((p (+ from i)) (q (+ at i))
                   (a (unit p)) (b (unit q)) (w 1))
              ;; pairs inside the two ranges only
              (when (and (<= #xD800 a #xDBFF) (< (1+ i) size)
                         (<= #xDC00 (unit (1+ p)) #xDFFF))
                (setf a (+ #x10000 (ash (- a #xD800) 10) (- (unit (1+ p)) #xDC00))
                      w 2))
              (when (and (<= #xD800 b #xDBFF) (< (1+ i) size)
                         (<= #xDC00 (unit (1+ q)) #xDFFF))
                (setf b (+ #x10000 (ash (- b #xD800) 10) (- (unit (1+ q)) #xDC00))))
              (unless (or (= a b) (= (canonicalize a t) (canonicalize b t)))
                (return nil))
              (incf i w))))
        (dotimes (i size t)
          (let ((a (unit (+ from i))) (b (unit (+ at i))))
            (unless (or (= a b) (= (canonicalize a nil) (canonicalize b nil)))
              (return nil)))))))

;;; ---- the search

(defconstant +stack-kept+ 65536
  "A stack longer than this is not kept for the next match.")

(defun regex-match (regex string start &key (sticky (regex-sticky regex)))
  "Match REGEX against STRING: the first match that begins at START or
later, or with STICKY only a match that begins at START.  NIL, or a
simple-vector of the start and end of each group (see package.lisp)."
  (declare (type regex regex) (string string) (fixnum start))
  (let* ((str (if (typep string 'subject) string (coerce string 'subject)))
         (len (length str))
         ;; taken out of the regex while it is used, so that a match inside
         ;; a match (or in another thread) makes its own
         (state (or (shiftf (regex-state regex) nil)
                    (make-match-state
                     (make-array (regex-register-count regex)
                                 :element-type '(signed-byte 32) :initial-element -1)
                     (make-array 256 :element-type '(signed-byte 32)))))
         (regs (match-state-registers state))
         (unicode (regex-unicode regex))
         (found nil))
    (declare (type subject str) (fixnum len) (type program regs))
    (when (<= 0 start len)
      ;; V8 begins at the start of a surrogate pair, never inside it
      (when (and unicode (> start 0) (< start len)
                 (<= #xDC00 (unit start) #xDFFF)
                 (<= #xD800 (unit (1- start)) #xDBFF))
        (decf start))
      (cond
        (sticky (setq found (run-program regex str start state)))
        ((regex-anchored regex)
         (when (= start 0) (setq found (run-program regex str 0 state))))
        (t
         (setq found (search-forward regex str start state)))))
    (prog1
        (when found
          (let* ((n (* 2 (1+ (regex-group-count regex))))
                 (result (make-array n)))
            (dotimes (i n)
              (setf (svref result i) (aref regs i)))
            (fill regs -1)
            result))
      (when (> (length (match-state-stack state)) +stack-kept+)
        (setf (match-state-stack state)
              (make-array 256 :element-type '(signed-byte 32))))
      (setf (regex-state regex) state))))

(defun search-forward (regex str start state)
  (declare (type regex regex) (type subject str) (fixnum start)
           (type match-state state)
           (optimize (speed 3) (safety 0)))
  (let ((len (length str))
        (prefix (regex-prefix regex))
        (first (regex-first regex))
        (i start))
    (declare (fixnum len i))
    ;; every code unit is tried, also with u or v, as V8 does
    (macrolet ((advance () `(setq i (1+ i))))
      (cond
        (prefix
         (let* ((prefix prefix)
                (size (length prefix))
                (c0 (char-code (schar prefix 0)))
                (last (- len size)))
           (declare (type subject prefix) (fixnum size c0 last))
           (loop
             (when (> i last) (return nil))
             (when (and (= (unit i) c0)
                        (do ((k 1 (1+ k)))
                            ((>= k size) t)
                          (declare (fixnum k))
                          (unless (char= (schar prefix k) (schar str (+ i k)))
                            (return nil)))
                        (run-program regex str i state))
               (return t))
             (advance))))
        (first
         (let ((first first))
           (declare (type cclass first))
           (loop
             (when (>= i len) (return nil))
             (when (and (class-has-unit-p first (unit i))
                        (run-program regex str i state))
               (return t))
             (advance))))
        (t
         (loop
           (when (run-program regex str i state) (return t))
           (when (>= i len) (return nil))
           (advance)))))))
