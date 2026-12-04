;;;; WebAssembly: decoding and validating the binary format, and compiling
;;;; the function bodies for the interpreter (wasm-exec.lisp).
;;;;
;;;; What is accepted: WebAssembly 1.0 (MVP) with the extensions of 2.0
;;;; that compilers emit today: sign extension, saturating truncation,
;;;; multiple values, bulk memory and reference types (funcref and
;;;; externref, several tables).  SIMD, threads (a shared memory), tags and
;;;; exceptions, GC, memory64 and multiple memories are not: such a module
;;;; is a compile error.
;;;;
;;;; DECODE-WASM-MODULE validates as it decodes (the algorithm of the
;;;; appendix of the specification: a stack of operand types and a stack of
;;;; control frames) and compiles each function body at once to a simple
;;;; vector, the code of the interpreter.  An instruction there is its
;;;; opcode (the byte of the binary format; 0xFC N is #xE0 + N) followed by
;;;; its immediates.  block, loop and end vanish: the branches carry their
;;;; target (an index in the code), the number of values they carry and the
;;;; height of the stack of the frame (locals included) at the label, all
;;;; known statically.  So the interpreter keeps no stack of labels.
;;;;
;;;;   #x04 if          ELSE-PC (where to go when the condition is 0)
;;;;   #x05 else        END-PC (a jump: the end of the then branch)
;;;;   #x0C br          TARGET ARITY HEIGHT
;;;;   #x0D br_if       TARGET ARITY HEIGHT
;;;;   #x0E br_table    N, then N + 1 triples TARGET ARITY HEIGHT (the default last)
;;;;   #x0F return      ARITY (also at the end of the body)
;;;;   #x1B select      (select with types too)
;;;;   loads, stores    OFFSET
;;;;   the others       their indices or constants, decoded
;;;;
;;;; Errors: DECODE-WASM-MODULE throws (with THROW) the tag
;;;; %WASM-COMPILE-ERROR with a message string; WASM-COMPILE catches it.

(defpackage :clairn/js/wasm-module
  (:use :cl :clairn/util)
  (:import-from :clairn/js/float #:float32-bits-to-double #:make-double-from-bits)
  (:import-from :clairn/js/unicode #:utf8-decode-to-utf16)
  (:import-from :clairn/js/types #:code #:key)
  (:import-from :clairn/js/compile-core #:label)
  (:export #:+wasm-max-pages+ #:+wasm-max-table-size+ #:+wasm-page-size+ #:wasm-code-code
           #:wasm-code-local-inits #:wasm-code-max-height #:wasm-code-nlocals #:wasm-code-nparams
           #:wasm-code-type #:wasm-compile #:wasm-data-bytes #:wasm-data-memory #:wasm-data-mode
           #:wasm-data-offset #:wasm-elem-inits #:wasm-elem-mode #:wasm-elem-offset
           #:wasm-elem-table #:wasm-functype-key #:wasm-functype-params #:wasm-functype-results
           #:wasm-import-desc #:wasm-import-kind #:wasm-import-module #:wasm-import-name
           #:wasm-module-codes #:wasm-module-customs #:wasm-module-datas #:wasm-module-elems
           #:wasm-module-exports #:wasm-module-func-types #:wasm-module-globals
           #:wasm-module-imports #:wasm-module-memories #:wasm-module-start #:wasm-module-tables
           #:wasm-module-types))
(in-package :clairn/js/wasm-module)

;;; ---- types

(defvar *wasm-functype-keys* (make-hash-table :test 'equal)
  "(params . results) -> the same list, so that equal function types have EQ keys")

(defstruct (wasm-functype (:constructor %make-wasm-functype (params results key)))
  (params #() :type simple-vector)      ; value types: :i32 :i64 :f32 :f64 :funcref :externref
  (results #() :type simple-vector)
  key)                                  ; EQ for structurally equal types

(defun make-wasm-functype (params results)
  (let* ((k (cons (coerce params 'list) (coerce results 'list)))
         (key (or (gethash k *wasm-functype-keys*)
                  (setf (gethash k *wasm-functype-keys*) k))))
    (%make-wasm-functype (coerce params 'simple-vector) (coerce results 'simple-vector) key)))

(defstruct wasm-code
  ;; a function defined by the module, compiled
  type                                  ; its WASM-FUNCTYPE
  (nparams 0)
  (nlocals 0)                           ; parameters included
  (local-inits #())                     ; the initial values of the locals after the parameters
  (code #())                            ; the instructions (see the head of the file)
  (max-height 0)                        ; the most operands on the stack at once
  (index 0))                            ; its index in the function index space

(defstruct wasm-import
  module name
  kind                                  ; :function :table :memory :global
  desc)                                 ; a WASM-FUNCTYPE, (type min max), (min . max), (type . mutable)

(defstruct wasm-elem
  mode                                  ; :active :passive :declarative
  (table 0) offset                      ; for :active: the table and a constant expression
  type                                  ; :funcref or :externref
  inits)                                ; a vector of constant expressions

(defstruct wasm-data
  mode (memory 0) offset                ; :active or :passive
  bytes)

(defstruct wasm-module
  (types #())                           ; WASM-FUNCTYPEs
  (imports #())                         ; WASM-IMPORTs in order
  (func-types #())                      ; the type of each function (imported ones first)
  (codes #())                           ; WASM-CODE of each defined function
  (tables #())                          ; (type min max) of each table
  (memories #())                        ; (min . max) of each memory
  (globals #())                         ; (type mutable init) of each global (init NIL: imported)
  (exports #())                         ; (name kind index); kind :function :table :memory :global
  (start nil)
  (elems #())
  (datas #())
  (customs '())                         ; (name . octets), in order
  (bytes nil))                          ; the binary (for structured clone)

;;; A constant expression is a list of instructions (opcode . immediate):
;;; (#x41 . n) (#x42 . n) (#x43 . x) (#x44 . x) (#x23 . global) (#xD0 . type)
;;; (#xD2 . function) and the extended constants (#x6A) (#x6B) (#x6C) (#x7C)
;;; (#x7D) (#x7E).

;;; ---- reading the binary

(defun wasm-fail (control &rest args)
  (throw '%wasm-compile-error (apply #'format nil control args)))

(defstruct (wasm-reader (:conc-name wr-))
  (bytes nil :type (simple-array (unsigned-byte 8) (*)))
  (pos 0 :type fixnum)
  (end 0 :type fixnum))

(defun wr-byte (r)
  (let ((pos (wr-pos r)))
    (when (>= pos (wr-end r))
      (wasm-fail "unexpected end of section or function"))
    (setf (wr-pos r) (1+ pos))
    (aref (wr-bytes r) pos)))

(defun wr-leb (r bits signed)
  "An integer of BITS bits in LEB128 (SIGNED: two's complement)."
  (let ((result 0) (shift 0))
    (declare (fixnum shift))
    (loop
      (let ((b (wr-byte r)))
        (setf result (logior result (ash (logand b #x7F) shift)))
        (incf shift 7)
        (cond ((< b #x80)
               (when (> shift bits)
                 ;; the last byte: the bits beyond BITS must be zero (or
                 ;; the extension of the sign)
                 (let* ((used (- bits (- shift 7)))
                        (rest (ash (logand b #x7F) (- (if signed (1- used) used)))))
                   (unless (or (= rest 0)
                               (and signed (= rest (1- (ash 1 (- 8 used))))))
                     (wasm-fail "integer too large")))
                 (setf result (ldb (byte bits 0) result)))
               (return))
              ((>= shift bits) (wasm-fail "integer representation too long")))))
    (let ((n (min shift bits)))
      (if (and signed (logbitp (1- n) result))
          (- result (ash 1 n))
          result))))

(defun wr-u32 (r) (wr-leb r 32 nil))

(defun wr-count (r)
  "A u32 count of things that take at least a byte each."
  (let ((n (wr-u32 r)))
    (when (> n (- (wr-end r) (wr-pos r)))
      (wasm-fail "length out of bounds"))
    n))

(defun wr-u32-le (r)
  (let ((v 0))
    (dotimes (i 4 v)
      (setf v (logior v (ash (wr-byte r) (* 8 i)))))))

(defun wr-name (r)
  (let* ((n (wr-count r))
         (start (wr-pos r))
         (s (utf8-decode-to-utf16 (wr-bytes r) :start start :end (+ start n))))
    (unless s (wasm-fail "malformed UTF-8 encoding"))
    (setf (wr-pos r) (+ start n))
    s))

(defun wasm-valtype-of-byte (b)
  (case b
    (#x7F :i32) (#x7E :i64) (#x7D :f32) (#x7C :f64)
    (#x70 :funcref) (#x6F :externref)
    (t nil)))

(defun wr-valtype (r)
  (let ((b (wr-byte r)))
    (or (wasm-valtype-of-byte b)
        (wasm-fail "invalid value type 0x~(~2,'0X~)" b))))

(defun wr-reftype (r)
  (let ((type (wr-valtype r)))
    (unless (member type '(:funcref :externref))
      (wasm-fail "invalid reference type"))
    type))

(defun wr-limits (r max-limit what)
  "(min . max) with MAX NIL when absent."
  (let ((flag (wr-byte r)))
    (unless (member flag '(0 1))
      (if (member flag '(2 3))
          (wasm-fail "shared ~A is not supported" what)
          (wasm-fail "invalid ~A limits flags 0x~(~X~)" what flag)))
    (let ((min (wr-u32 r))
          (max (if (= flag 1) (wr-u32 r) nil)))
      (when (> min max-limit)
        (wasm-fail "initial ~A size (~D) is larger than implementation limit (~D)" what min max-limit))
      (when (and max (> max max-limit))
        (wasm-fail "maximum ~A size (~D) is larger than implementation limit (~D)" what max max-limit))
      (when (and max (< max min))
        (wasm-fail "maximum ~A size (~D) is smaller than the initial size (~D)" what max min))
      (cons min max))))

(defconstant +wasm-max-table-size+ 10000000)
(defconstant +wasm-page-size+ 65536)
(defconstant +wasm-max-pages+ 65536)

(defun wr-tabletype (r)
  (let ((type (wr-reftype r))
        (limits (wr-limits r +wasm-max-table-size+ "table")))
    (list type (car limits) (cdr limits))))

(defun wr-globaltype (r)
  (let ((type (wr-valtype r))
        (m (wr-byte r)))
    (unless (member m '(0 1)) (wasm-fail "invalid mutability"))
    (cons type (= m 1))))

;;; ---- constant expressions

(defun wr-const-expr (r module expected nglobals)
  "A constant expression of type EXPECTED.  NGLOBALS: the globals it may read."
  (let ((ops '()) (stack '()))
    (flet ((push-type (type) (push type stack))
           (pop-type (type)
             (unless (eq (pop stack) type) (wasm-fail "type error in constant expression"))))
      (loop
        (let ((op (wr-byte r)))
          (case op
            (#x0B (return))
            (#x41 (push (cons op (wr-leb r 32 t)) ops) (push-type :i32))
            (#x42 (push (cons op (wr-leb r 64 t)) ops) (push-type :i64))
            (#x43 (push (cons op (float32-bits-to-double (wr-u32-le r))) ops) (push-type :f32))
            (#x44 (let ((lo (wr-u32-le r)) (hi (wr-u32-le r)))
                    (push (cons op (make-double-from-bits hi lo)) ops))
             (push-type :f64))
            (#x23 (let ((index (wr-u32 r)))
                    (unless (< index nglobals) (wasm-fail "unknown global ~D" index))
                    (let ((g (aref (wasm-module-globals module) index)))
                      (when (second g)
                        (wasm-fail "mutable globals cannot be used in constant expressions"))
                      (push-type (first g)))
                    (push (cons op index) ops)))
            (#xD0 (let ((type (wr-reftype r))) (push (cons op type) ops) (push-type type)))
            (#xD2 (let ((index (wr-u32 r)))
                    (unless (< index (length (wasm-module-func-types module)))
                      (wasm-fail "unknown function ~D" index))
                    (push (cons op index) ops)
                    (push-type :funcref)))
            ((#x6A #x6B #x6C) (pop-type :i32) (pop-type :i32) (push-type :i32) (push (list op) ops))
            ((#x7C #x7D #x7E) (pop-type :i64) (pop-type :i64) (push-type :i64) (push (list op) ops))
            (t (wasm-fail "invalid opcode 0x~(~X~) in constant expression" op)))))
      (unless (and stack (null (cdr stack)) (eq (car stack) expected))
        (wasm-fail "type error in constant expression"))
      (nreverse ops))))

;;; ---- the signatures of the plain numeric instructions

(defvar *wasm-op-signatures*
  (let ((v (make-array 256 :initial-element nil)))
    (flet ((range (from to params result)
             (loop for op from from to to do (setf (svref v op) (cons params result)))))
      (range #x45 #x45 '(:i32) :i32)
      (range #x46 #x4F '(:i32 :i32) :i32)
      (range #x50 #x50 '(:i64) :i32)
      (range #x51 #x5A '(:i64 :i64) :i32)
      (range #x5B #x60 '(:f32 :f32) :i32)
      (range #x61 #x66 '(:f64 :f64) :i32)
      (range #x67 #x69 '(:i32) :i32)
      (range #x6A #x78 '(:i32 :i32) :i32)
      (range #x79 #x7B '(:i64) :i64)
      (range #x7C #x8A '(:i64 :i64) :i64)
      (range #x8B #x91 '(:f32) :f32)
      (range #x92 #x98 '(:f32 :f32) :f32)
      (range #x99 #x9F '(:f64) :f64)
      (range #xA0 #xA6 '(:f64 :f64) :f64)
      (range #xA7 #xA7 '(:i64) :i32)
      (range #xA8 #xA9 '(:f32) :i32)
      (range #xAA #xAB '(:f64) :i32)
      (range #xAC #xAD '(:i32) :i64)
      (range #xAE #xAF '(:f32) :i64)
      (range #xB0 #xB1 '(:f64) :i64)
      (range #xB2 #xB3 '(:i32) :f32)
      (range #xB4 #xB5 '(:i64) :f32)
      (range #xB6 #xB6 '(:f64) :f32)
      (range #xB7 #xB8 '(:i32) :f64)
      (range #xB9 #xBA '(:i64) :f64)
      (range #xBB #xBB '(:f32) :f64)
      (range #xBC #xBC '(:f32) :i32)
      (range #xBD #xBD '(:f64) :i64)
      (range #xBE #xBE '(:i32) :f32)
      (range #xBF #xBF '(:i64) :f64)
      (range #xC0 #xC1 '(:i32) :i32)
      (range #xC2 #xC4 '(:i64) :i64)
      ;; 0xFC 0..7, the saturating truncations, at #xE0 + N
      (range #xE0 #xE1 '(:f32) :i32)
      (range #xE2 #xE3 '(:f64) :i32)
      (range #xE4 #xE5 '(:f32) :i64)
      (range #xE6 #xE7 '(:f64) :i64))
    v)
  "opcode -> (param-types . result-type) for the instructions without immediates")

(defvar *wasm-memory-ops*
  (let ((v (make-array 256 :initial-element nil)))
    ;; opcode -> (type log2-of-the-size . store-p)
    (loop for (op type size store) in
          '((#x28 :i32 2 nil) (#x29 :i64 3 nil) (#x2A :f32 2 nil) (#x2B :f64 3 nil)
            (#x2C :i32 0 nil) (#x2D :i32 0 nil) (#x2E :i32 1 nil) (#x2F :i32 1 nil)
            (#x30 :i64 0 nil) (#x31 :i64 0 nil) (#x32 :i64 1 nil) (#x33 :i64 1 nil)
            (#x34 :i64 2 nil) (#x35 :i64 2 nil)
            (#x36 :i32 2 t) (#x37 :i64 3 t) (#x38 :f32 2 t) (#x39 :f64 3 t)
            (#x3A :i32 0 t) (#x3B :i32 1 t) (#x3C :i64 0 t) (#x3D :i64 1 t) (#x3E :i64 2 t))
          do (setf (svref v op) (list* type size store)))
    v))

;;; ---- validating and compiling a function body

(defstruct (wasm-ctrl (:conc-name ctrl-))
  opcode                                ; #x02 block, #x03 loop, #x04 if, #x05 else, #x00 the function
  start-types end-types                 ; lists
  (height 0)                            ; of the operand stack at the start
  (unreachable nil)
  (start-pc 0)                          ; loop: the target of its branches
  (fixups '())                          ; places in the code to set to the end
  (else-fixup nil))                     ; if: the place to set to the else branch

(defstruct (wasm-validator (:conc-name wv-))
  (vals (make-array 16 :adjustable t :fill-pointer 0))
  (ctrls (make-array 8 :adjustable t :fill-pointer 0))
  (code (make-array 64 :adjustable t :fill-pointer 0))
  (max-height 0)
  (nlocals 0))

(defun wasm-value-type-p (type)
  (member type '(:i32 :i64 :f32 :f64 :funcref :externref)))

(defun wasm-validate-body (r module functype local-types refs)
  "Validate and compile the expression of a body at R.  Returns the code and the most operands."
  (let* ((v (make-wasm-validator))
         (vals (wv-vals v))
         (ctrls (wv-ctrls v))
         (code (wv-code v))
         (nlocals (length local-types))
         (types (wasm-module-types module))
         (func-types (wasm-module-func-types module))
         (tables (wasm-module-tables module))
         (globals (wasm-module-globals module))
         (has-memory (> (length (wasm-module-memories module)) 0))
         (data-count (wasm-module-datas module)) ; an integer while decoding, or NIL
         (nelems (length (wasm-module-elems module))))
    (labels ((push-val (type)
               (vector-push-extend type vals)
               (when (> (fill-pointer vals) (wv-max-height v))
                 (setf (wv-max-height v) (fill-pointer vals))))
             (top-ctrl () (aref ctrls (1- (fill-pointer ctrls))))
             (pop-val ()
               (let ((frame (top-ctrl)))
                 (cond ((> (fill-pointer vals) (ctrl-height frame)) (vector-pop vals))
                       ((ctrl-unreachable frame) :unknown)
                       (t (wasm-fail "type mismatch: not enough operands")))))
             (pop-expect (expected)
               (let ((actual (pop-val)))
                 (unless (or (eq actual expected) (eq actual :unknown) (eq expected :unknown))
                   (wasm-fail "type mismatch: expected ~(~A~), got ~(~A~)" expected actual))
                 actual))
             (push-vals (types) (dolist (type types) (push-val type)))
             (pop-vals (types)
               (let ((popped '()))
                 (dolist (type (reverse types) popped)
                   (push (pop-expect type) popped))))
             (push-ctrl (opcode in out)
               (vector-push-extend (make-wasm-ctrl :opcode opcode :start-types in :end-types out
                                                   :height (fill-pointer vals)
                                                   :start-pc (fill-pointer code))
                                   ctrls)
               (push-vals in))
             (pop-ctrl ()
               (let ((frame (top-ctrl)))
                 (pop-vals (ctrl-end-types frame))
                 (unless (= (fill-pointer vals) (ctrl-height frame))
                   (wasm-fail "type mismatch: values remaining on stack at end of block"))
                 (vector-pop ctrls)))
             (label-types (frame)
               (if (eql (ctrl-opcode frame) #x03) (ctrl-start-types frame) (ctrl-end-types frame)))
             (unreachable ()
               (let ((frame (top-ctrl)))
                 (setf (fill-pointer vals) (ctrl-height frame)
                       (ctrl-unreachable frame) t)))
             (emit (x) (vector-push-extend x code))
             (pc () (fill-pointer code))
             (label (depth)
               (unless (< depth (fill-pointer ctrls)) (wasm-fail "invalid branch depth: ~D" depth))
               (aref ctrls (- (fill-pointer ctrls) 1 depth)))
             (emit-target (frame)
               ;; TARGET ARITY HEIGHT for a branch to FRAME
               (if (eql (ctrl-opcode frame) #x03)
                   (emit (ctrl-start-pc frame))
                   (progn (push (pc) (ctrl-fixups frame)) (emit 0)))
               (emit (length (label-types frame)))
               (emit (+ nlocals (ctrl-height frame))))
             (block-type ()
               ;; (values params results)
               (let ((b (wr-byte r)))
                 (cond ((= b #x40) (values '() '()))
                       ((wasm-valtype-of-byte b) (values '() (list (wasm-valtype-of-byte b))))
                       (t (decf (wr-pos r))
                          (let ((index (wr-leb r 33 t)))
                            (unless (< -1 index (length types)) (wasm-fail "invalid block type"))
                            (let ((ft (aref types index)))
                              (values (coerce (wasm-functype-params ft) 'list)
                                      (coerce (wasm-functype-results ft) 'list))))))))
             (memarg (size)
               (let ((align (wr-u32 r))
                     (offset (wr-u32 r)))
                 (unless has-memory (wasm-fail "memory instruction with no memory"))
                 (when (> align size) (wasm-fail "invalid alignment; expected maximum alignment is ~D, actual alignment is ~D" size align))
                 offset))
             (memory-zero ()
               (unless (= (wr-byte r) 0) (wasm-fail "invalid memory index"))
               (unless has-memory (wasm-fail "memory instruction with no memory")))
             (table-type (index)
               (unless (< index (length tables)) (wasm-fail "table index ~D out of bounds" index))
               (first (aref tables index)))
             (check-data (index)
               (unless data-count (wasm-fail "data count section required"))
               (unless (< index data-count) (wasm-fail "invalid data segment index: ~D" index)))
             (check-elem (index)
               (unless (< index nelems) (wasm-fail "invalid element segment index: ~D" index))
               (wasm-elem-type (aref (wasm-module-elems module) index))))
      (push-ctrl #x00 '() (coerce (wasm-functype-results functype) 'list))
      (loop
        (when (= (fill-pointer ctrls) 0)
          (return))
        (let ((op (wr-byte r)))
          (case op
            (#x00 (emit #x00) (unreachable))
            (#x01 nil)
            ((#x02 #x03)
             (multiple-value-bind (in out) (block-type)
               (pop-vals in)
               (push-ctrl op in out)))
            (#x04
             (multiple-value-bind (in out) (block-type)
               (pop-expect :i32)
               (pop-vals in)
               (push-ctrl op in out)
               (emit #x04)
               (setf (ctrl-else-fixup (top-ctrl)) (pc))
               (emit 0)))
            (#x05
             (let ((frame (top-ctrl)))
               (unless (eql (ctrl-opcode frame) #x04) (wasm-fail "else does not match an if"))
               (pop-ctrl)
               (emit #x05)
               (push (pc) (ctrl-fixups frame))
               (emit 0)
               (setf (aref code (ctrl-else-fixup frame)) (pc)
                     (ctrl-else-fixup frame) nil
                     (ctrl-opcode frame) #x05
                     (ctrl-unreachable frame) nil)
               (vector-push-extend frame ctrls)
               (push-vals (ctrl-start-types frame))))
            (#x0B
             (let ((frame (pop-ctrl)))
               (when (eql (ctrl-opcode frame) #x04)
                 (unless (equal (ctrl-start-types frame) (ctrl-end-types frame))
                   (wasm-fail "type mismatch in if without else"))
                 (setf (aref code (ctrl-else-fixup frame)) (pc)))
               (dolist (place (ctrl-fixups frame))
                 (setf (aref code place) (pc)))
               (push-vals (ctrl-end-types frame))
               (when (= (fill-pointer ctrls) 0)
                 (emit #x0F)
                 (emit (length (ctrl-end-types frame))))))
            (#x0C
             (let ((frame (label (wr-u32 r))))
               (pop-vals (label-types frame))
               (emit #x0C)
               (emit-target frame)
               (unreachable)))
            (#x0D
             (let ((frame (label (wr-u32 r))))
               (pop-expect :i32)
               (push-vals (pop-vals (label-types frame)))
               (emit #x0D)
               (emit-target frame)))
            (#x0E
             (let* ((n (wr-count r))
                    (depths (loop repeat n collect (wr-u32 r)))
                    (default (label (wr-u32 r)))
                    (arity (length (label-types default))))
               (pop-expect :i32)
               (emit #x0E)
               (emit n)
               (dolist (depth depths)
                 (let ((frame (label depth)))
                   (unless (= (length (label-types frame)) arity)
                     (wasm-fail "type mismatch in br_table target"))
                   (push-vals (pop-vals (label-types frame)))
                   (emit-target frame)))
               (pop-vals (label-types default))
               (emit-target default)
               (unreachable)))
            (#x0F
             (pop-vals (ctrl-end-types (aref ctrls 0)))
             (emit #x0F)
             (emit (length (ctrl-end-types (aref ctrls 0))))
             (unreachable))
            (#x10
             (let ((index (wr-u32 r)))
               (unless (< index (length func-types)) (wasm-fail "function index #~D is out of bounds" index))
               (let ((ft (aref func-types index)))
                 (pop-vals (coerce (wasm-functype-params ft) 'list))
                 (push-vals (coerce (wasm-functype-results ft) 'list)))
               (emit #x10)
               (emit index)))
            (#x11
             (let ((type-index (wr-u32 r))
                   (table (wr-u32 r)))
               (unless (< type-index (length types)) (wasm-fail "invalid signature index: ~D" type-index))
               (unless (eq (table-type table) :funcref)
                 (wasm-fail "call_indirect: immediate table #~D is not of a function type" table))
               (pop-expect :i32)
               (let ((ft (aref types type-index)))
                 (pop-vals (coerce (wasm-functype-params ft) 'list))
                 (push-vals (coerce (wasm-functype-results ft) 'list)))
               (emit #x11)
               (emit type-index)
               (emit table)))
            (#x1A (pop-val) (emit #x1A))
            (#x1B
             (pop-expect :i32)
             (let ((t1 (pop-val))
                   (t2 (pop-val)))
               (unless (and (member t1 '(:i32 :i64 :f32 :f64 :unknown))
                            (member t2 '(:i32 :i64 :f32 :f64 :unknown)))
                 (wasm-fail "type mismatch in select"))
               (unless (or (eq t1 t2) (eq t1 :unknown) (eq t2 :unknown))
                 (wasm-fail "type mismatch in select"))
               (push-val (if (eq t1 :unknown) t2 t1))
               (emit #x1B)))
            (#x1C
             (unless (= (wr-u32 r) 1) (wasm-fail "invalid number of types for select"))
             (let ((type (wr-valtype r)))
               (pop-expect :i32)
               (pop-expect type)
               (pop-expect type)
               (push-val type)
               (emit #x1B)))
            ((#x20 #x21 #x22)
             (let ((index (wr-u32 r)))
               (unless (< index nlocals) (wasm-fail "invalid local index: ~D" index))
               (let ((type (aref local-types index)))
                 (case op
                   (#x20 (push-val type))
                   (#x21 (pop-expect type))
                   (#x22 (pop-expect type) (push-val type))))
               (emit op)
               (emit index)))
            ((#x23 #x24)
             (let ((index (wr-u32 r)))
               (unless (< index (length globals)) (wasm-fail "Invalid global index: ~D" index))
               (let ((g (aref globals index)))
                 (if (= op #x23)
                     (push-val (first g))
                     (progn
                       (unless (second g) (wasm-fail "immutable global #~D cannot be assigned" index))
                       (pop-expect (first g)))))
               (emit op)
               (emit index)))
            ((#x25 #x26)
             (let* ((index (wr-u32 r))
                    (type (table-type index)))
               (if (= op #x25)
                   (progn (pop-expect :i32) (push-val type))
                   (progn (pop-expect type) (pop-expect :i32)))
               (emit op)
               (emit index)))
            ((#x28 #x29 #x2A #x2B #x2C #x2D #x2E #x2F #x30 #x31 #x32 #x33 #x34 #x35
              #x36 #x37 #x38 #x39 #x3A #x3B #x3C #x3D #x3E)
             (destructuring-bind (type size . store) (svref *wasm-memory-ops* op)
               (let ((offset (memarg size)))
                 (if store
                     (progn (pop-expect type) (pop-expect :i32))
                     (progn (pop-expect :i32) (push-val type)))
                 (emit op)
                 (emit offset))))
            (#x3F (memory-zero) (push-val :i32) (emit op))
            (#x40 (memory-zero) (pop-expect :i32) (push-val :i32) (emit op))
            (#x41 (emit op) (emit (wr-leb r 32 t)) (push-val :i32))
            (#x42 (emit op) (emit (wr-leb r 64 t)) (push-val :i64))
            (#x43 (emit op) (emit (float32-bits-to-double (wr-u32-le r))) (push-val :f32))
            (#x44 (emit op)
             (let ((lo (wr-u32-le r)) (hi (wr-u32-le r)))
               (emit (make-double-from-bits hi lo)))
             (push-val :f64))
            (#xD0 (push-val (wr-reftype r)) (emit op))
            (#xD1
             (let ((type (pop-val)))
               (unless (member type '(:funcref :externref :unknown))
                 (wasm-fail "ref.is_null: expected a reference")))
             (push-val :i32)
             (emit op))
            (#xD2
             (let ((index (wr-u32 r)))
               (unless (< index (length func-types)) (wasm-fail "function index #~D is out of bounds" index))
               (unless (gethash index refs) (wasm-fail "undeclared reference to function #~D" index))
               (push-val :funcref)
               (emit op)
               (emit index)))
            (#xFC
             (let ((sub (wr-u32 r)))
               (case sub
                 ((0 1 2 3 4 5 6 7)
                  (let ((sig (svref *wasm-op-signatures* (+ #xE0 sub))))
                    (pop-vals (car sig))
                    (push-val (cdr sig))
                    (emit (+ #xE0 sub))))
                 (8 (let ((index (wr-u32 r)))
                      (memory-zero)
                      (check-data index)
                      (pop-vals '(:i32 :i32 :i32))
                      (emit (+ #xE0 sub)) (emit index)))
                 (9 (let ((index (wr-u32 r)))
                      (check-data index)
                      (emit (+ #xE0 sub)) (emit index)))
                 (10 (memory-zero) (memory-zero)
                  (pop-vals '(:i32 :i32 :i32))
                  (emit (+ #xE0 sub)))
                 (11 (memory-zero)
                  (pop-vals '(:i32 :i32 :i32))
                  (emit (+ #xE0 sub)))
                 (12 (let* ((elem (wr-u32 r))
                            (table (wr-u32 r))
                            (etype (check-elem elem)))
                       (unless (eq etype (table-type table)) (wasm-fail "type mismatch in table.init"))
                       (pop-vals '(:i32 :i32 :i32))
                       (emit (+ #xE0 sub)) (emit elem) (emit table)))
                 (13 (let ((elem (wr-u32 r)))
                       (check-elem elem)
                       (emit (+ #xE0 sub)) (emit elem)))
                 (14 (let ((dst (wr-u32 r))
                           (src (wr-u32 r)))
                       (unless (eq (table-type dst) (table-type src))
                         (wasm-fail "type mismatch in table.copy"))
                       (pop-vals '(:i32 :i32 :i32))
                       (emit (+ #xE0 sub)) (emit dst) (emit src)))
                 (15 (let* ((table (wr-u32 r))
                            (type (table-type table)))
                       (pop-expect :i32)
                       (pop-expect type)
                       (push-val :i32)
                       (emit (+ #xE0 sub)) (emit table)))
                 (16 (let ((table (wr-u32 r)))
                       (table-type table)
                       (push-val :i32)
                       (emit (+ #xE0 sub)) (emit table)))
                 (17 (let* ((table (wr-u32 r))
                            (type (table-type table)))
                       (pop-expect :i32)
                       (pop-expect type)
                       (pop-expect :i32)
                       (emit (+ #xE0 sub)) (emit table)))
                 (t (wasm-fail "invalid numeric opcode: 0xfc~(~2,'0X~)" sub)))))
            (t
             (let ((sig (and (< op #xC5) (svref *wasm-op-signatures* op))))
               (unless sig (wasm-fail "invalid opcode 0x~(~X~)" op))
               (pop-vals (car sig))
               (push-val (cdr sig))
               (emit op)))))))
    (values (coerce code 'simple-vector) (wv-max-height v))))

;;; ---- the module

(defconstant +wasm-max-locals+ 50000)

(defun wasm-section-rank (id)
  ;; the order of the sections: the data count section (12) comes between
  ;; the element (9) and code (10) sections
  (case id
    (12 19/2)
    (t id)))

(defun wasm-zero-value (type)
  (case type
    ((:i32 :i64) 0)
    ((:f32 :f64) 0d0)
    (t :null)))

(defun decode-wasm-module (bytes)
  "Decode and validate the octets BYTES (a fresh (unsigned-byte 8) vector):
a WASM-MODULE.  Throws %WASM-COMPILE-ERROR."
  (let ((r (make-wasm-reader :bytes bytes :pos 0 :end (length bytes)))
        (module (make-wasm-module :bytes bytes))
        (types '()) (imports '()) (func-types '()) (defined-types '())
        (tables '()) (memories '()) (globals '()) (exports '())
        (elems '()) (datas '()) (data-count nil) (codes '())
        (last-rank 0)
        (refs (make-hash-table)))
    (unless (and (>= (length bytes) 4)
                 (= (aref bytes 0) 0) (= (aref bytes 1) #x61)
                 (= (aref bytes 2) #x73) (= (aref bytes 3) #x6D))
      (wasm-fail "expected magic word 00 61 73 6d"))
    (setf (wr-pos r) 4)
    (unless (and (>= (length bytes) 8)
                 (= (wr-u32-le r) 1))
      (wasm-fail "expected version 01 00 00 00"))
    (flet ((sync ()
             ;; what the instructions and the expressions see while decoding
             (setf (wasm-module-types module) (coerce (reverse types) 'simple-vector)
                   (wasm-module-func-types module) (coerce (reverse func-types) 'simple-vector)
                   (wasm-module-tables module) (coerce (reverse tables) 'simple-vector)
                   (wasm-module-memories module) (coerce (reverse memories) 'simple-vector)
                   (wasm-module-globals module) (coerce (reverse globals) 'simple-vector)
                   (wasm-module-elems module) (coerce (reverse elems) 'simple-vector)
                   (wasm-module-datas module) data-count))
           (type-at (index)
             (let ((v (wasm-module-types module)))
               (unless (< index (length v)) (wasm-fail "signature index ~D out of bounds" index))
               (aref v index))))
      (loop while (< (wr-pos r) (length bytes))
            do (let* ((id (wr-byte r))
                      (size (wr-u32 r))
                      (start (wr-pos r))
                      (end (+ start size)))
                 (when (> end (length bytes))
                   (wasm-fail "section (code ~D) extends past end of the module (length ~D, remaining bytes ~D)"
                              id size (- (length bytes) start)))
                 (unless (= id 0)
                   (unless (<= 1 id 12) (wasm-fail "unknown section code #x~(~X~)" id))
                   (let ((rank (wasm-section-rank id)))
                     (unless (> rank last-rank) (wasm-fail "unexpected section <~D>" id))
                     (setf last-rank rank)))
                 (setf (wr-end r) end)
                 (sync)
                 (case id
                   (0 (let ((name (wr-name r)))
                        (push (cons name (subseq bytes (wr-pos r) end)) (wasm-module-customs module))
                        (setf (wr-pos r) end)))
                   (1 (dotimes (i (wr-count r))
                        (let ((form (wr-byte r)))
                          (unless (= form #x60) (wasm-fail "invalid function type form 0x~(~X~)" form))
                          (let ((params (loop repeat (wr-count r) collect (wr-valtype r)))
                                (results (loop repeat (wr-count r) collect (wr-valtype r))))
                            (push (make-wasm-functype params results) types)))))
                   (2 (dotimes (i (wr-count r))
                        (let ((mod (wr-name r))
                              (name (wr-name r))
                              (kind (wr-byte r)))
                          (sync)
                          (push
                           (case kind
                             (0 (let ((ft (type-at (wr-u32 r))))
                                  (push ft func-types)
                                  (make-wasm-import :module mod :name name :kind :function :desc ft)))
                             (1 (let ((tt (wr-tabletype r)))
                                  (push tt tables)
                                  (make-wasm-import :module mod :name name :kind :table :desc tt)))
                             (2 (let ((limits (wr-limits r +wasm-max-pages+ "memory")))
                                  (push limits memories)
                                  (make-wasm-import :module mod :name name :kind :memory :desc limits)))
                             (3 (let ((gt (wr-globaltype r)))
                                  (push (list (car gt) (cdr gt) nil) globals)
                                  (make-wasm-import :module mod :name name :kind :global :desc gt)))
                             (t (wasm-fail "invalid import kind ~D" kind)))
                           imports))))
                   (3 (dotimes (i (wr-count r))
                        (let ((ft (type-at (wr-u32 r))))
                          (push ft func-types)
                          (push ft defined-types))))
                   (4 (dotimes (i (wr-count r))
                        (push (wr-tabletype r) tables)))
                   (5 (dotimes (i (wr-count r))
                        (push (wr-limits r +wasm-max-pages+ "memory") memories)))
                   (6 (dotimes (i (wr-count r))
                        (sync)
                        (let* ((gt (wr-globaltype r))
                               (init (wr-const-expr r module (car gt) (length globals))))
                          (push (list (car gt) (cdr gt) init) globals))))
                   (7 (let ((names (make-hash-table :test 'equal)))
                        (dotimes (i (wr-count r))
                          (let* ((name (wr-name r))
                                 (kind (wr-byte r))
                                 (index (wr-u32 r))
                                 (k (case kind (0 :function) (1 :table) (2 :memory) (3 :global)
                                          (t (wasm-fail "invalid export kind ~D" kind))))
                                 (count (length (ecase k
                                                  (:function func-types) (:table tables)
                                                  (:memory memories) (:global globals)))))
                            (unless (< index count)
                              (wasm-fail "~(~A~) index ~D out of bounds" k index))
                            (when (gethash name names) (wasm-fail "Duplicate export name '~A'" name))
                            (setf (gethash name names) t)
                            (when (eq k :function) (setf (gethash index refs) t))
                            (push (list name k index) exports)))))
                   (8 (let ((index (wr-u32 r)))
                        (unless (< index (length func-types)) (wasm-fail "start function index ~D out of bounds" index))
                        (let ((ft (nth (- (length func-types) 1 index) func-types)))
                          (unless (and (= (length (wasm-functype-params ft)) 0)
                                       (= (length (wasm-functype-results ft)) 0))
                            (wasm-fail "invalid start function: non-zero parameter or return count")))
                        (setf (wasm-module-start module) index)))
                   (9 (dotimes (i (wr-count r))
                        (sync)
                        (push (wasm-decode-elem r module refs) elems)))
                   (12 (setf data-count (wr-u32 r)))
                   (10 (let ((n (wr-count r))
                             (nimported (- (length func-types) (length defined-types)))
                             (dtypes (reverse defined-types)))
                         (unless (= n (length defined-types))
                           (wasm-fail "function body count ~D mismatch (~D expected)" n (length defined-types)))
                         ;; the globals and the elements may also declare references
                         (dolist (g globals)
                           (dolist (op (third g))
                             (when (eql (car op) #xD2) (setf (gethash (cdr op) refs) t))))
                         (dotimes (i n)
                           (let* ((size (wr-u32 r))
                                  (body-end (+ (wr-pos r) size)))
                             (when (> body-end end) (wasm-fail "function body extends past the section"))
                             (setf (wr-end r) body-end)
                             (let* ((ft (pop dtypes))
                                    (params (wasm-functype-params ft))
                                    (locals (make-array (length params) :adjustable t
                                                                        :fill-pointer (length params)
                                                                        :initial-contents params)))
                               (dotimes (j (wr-count r))
                                 (let ((count (wr-u32 r))
                                       (type (wr-valtype r)))
                                   (when (> (+ count (fill-pointer locals)) +wasm-max-locals+)
                                     (wasm-fail "local count too large"))
                                   (dotimes (k count) (vector-push-extend type locals))))
                               (multiple-value-bind (code height)
                                   (wasm-validate-body r module ft (coerce locals 'simple-vector) refs)
                                 (unless (= (wr-pos r) body-end)
                                   (wasm-fail "operators remaining after end of function"))
                                 (push (make-wasm-code
                                        :type ft :nparams (length params) :nlocals (fill-pointer locals)
                                        :local-inits (map 'simple-vector #'wasm-zero-value
                                                          (subseq locals (length params)))
                                        :code code :max-height height :index (+ nimported i))
                                       codes)))
                             (setf (wr-end r) end)))))
                   (11 (let ((n (wr-count r)))
                         (when (and data-count (/= n data-count))
                           (wasm-fail "data segments count ~D mismatch (~D expected)" n data-count))
                         (dotimes (i n)
                           (push (wasm-decode-data r module (length globals) (length memories)) datas)))))
                 (unless (= (wr-pos r) end)
                   (wasm-fail "section was ~A than expected size (~D bytes expected, ~D decoded)"
                              (if (< (wr-pos r) end) "longer" "shorter") size (- (wr-pos r) start)))
                 (setf (wr-end r) (length bytes))))
      (when (> (length memories) 1) (wasm-fail "At most one memory is supported"))
      (unless (= (length codes) (length defined-types))
        (wasm-fail "function count is ~D, but code section is absent" (length defined-types)))
      (when (and data-count (/= data-count (length datas)))
        (wasm-fail "data segments count 0 mismatch (~D expected)" data-count))
      (sync)
      (setf (wasm-module-imports module) (coerce (reverse imports) 'simple-vector)
            (wasm-module-codes module) (coerce (reverse codes) 'simple-vector)
            (wasm-module-exports module) (coerce (reverse exports) 'simple-vector)
            (wasm-module-datas module) (coerce (reverse datas) 'simple-vector)
            (wasm-module-customs module) (reverse (wasm-module-customs module)))
      module)))

(defun wasm-decode-elem (r module refs)
  (let ((flags (wr-u32 r))
        (nglobals (length (wasm-module-globals module)))
        (elem (make-wasm-elem :type :funcref)))
    (unless (<= flags 7) (wasm-fail "illegal flag value ~D" flags))
    (setf (wasm-elem-mode elem)
          (cond ((logbitp 0 flags) (if (logbitp 1 flags) :declarative :passive))
                (t :active)))
    (when (eq (wasm-elem-mode elem) :active)
      (setf (wasm-elem-table elem) (if (logbitp 1 flags) (wr-u32 r) 0)
            (wasm-elem-offset elem) (wr-const-expr r module :i32 nglobals)))
    ;; the element kind (0: funcref) or the reference type
    (when (or (logbitp 0 flags) (logbitp 1 flags))
      (if (logbitp 2 flags)
          (setf (wasm-elem-type elem) (wr-reftype r))
          (unless (= (wr-byte r) 0) (wasm-fail "invalid element kind"))))
    (let ((n (wr-count r))
          (nfuncs (length (wasm-module-func-types module))))
      (setf (wasm-elem-inits elem)
            (coerce
             (loop repeat n
                   collect (if (logbitp 2 flags)
                               (let ((expr (wr-const-expr r module (wasm-elem-type elem) nglobals)))
                                 (dolist (op expr)
                                   (when (eql (car op) #xD2) (setf (gethash (cdr op) refs) t)))
                                 expr)
                               (let ((index (wr-u32 r)))
                                 (unless (< index nfuncs)
                                   (wasm-fail "element function index ~D out of bounds" index))
                                 (setf (gethash index refs) t)
                                 (list (cons #xD2 index)))))
             'simple-vector)))
    (when (eq (wasm-elem-mode elem) :active)
      (let ((tables (wasm-module-tables module))
            (table (wasm-elem-table elem)))
        (unless (< table (length tables)) (wasm-fail "out of bounds table index ~D" table))
        (unless (eq (first (aref tables table)) (wasm-elem-type elem))
          (wasm-fail "type mismatch in element segment"))))
    elem))

(defun wasm-decode-data (r module nglobals nmemories)
  (let ((flags (wr-u32 r))
        (data (make-wasm-data)))
    (case flags
      (0 (setf (wasm-data-mode data) :active))
      (1 (setf (wasm-data-mode data) :passive))
      (2 (setf (wasm-data-mode data) :active
               (wasm-data-memory data) (wr-u32 r)))
      (t (wasm-fail "illegal flag value ~D" flags)))
    (when (eq (wasm-data-mode data) :active)
      (unless (< (wasm-data-memory data) nmemories)
        (wasm-fail "invalid memory index ~D for data section" (wasm-data-memory data)))
      (setf (wasm-data-offset data) (wr-const-expr r module :i32 nglobals)))
    (let ((n (wr-count r))
          (start (wr-pos r)))
      (setf (wasm-data-bytes data) (subseq (wr-bytes r) start (+ start n))
            (wr-pos r) (+ start n)))
    data))

(defun wasm-compile (bytes)
  "Two values: the WASM-MODULE of the octets BYTES, or NIL and the message
of the compile error."
  (let* ((module nil)
         (message (catch '%wasm-compile-error
                    (setf module (decode-wasm-module bytes))
                    nil)))
    (if module (values module nil) (values nil message))))
