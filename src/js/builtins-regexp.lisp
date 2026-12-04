;;;; Built-ins: RegExp, RegExp.prototype, the RegExp String Iterator.
;;;;
;;;; A RegExp object is a JS-REGEXP: SOURCE and FLAGS are the strings given
;;;; ([[OriginalSource]], [[OriginalFlags]]), MATCHER the compiled regex of
;;;; clairn/regex, DATA a fixnum: one bit for each flag, one that says
;;;; whether the legacy static properties follow this object, and from bit
;;;; 9 up the number of the realm that made it.  Its lastIndex is an
;;;; ordinary data property that is always in slot 0.
;;;;
;;;; The algorithms of the specification (RegExpExec through the property
;;;; `exec`, the flags through the property `flags` ...) are followed
;;;; literally by the *-generic functions.  In front of them are fast paths
;;;; for a "pristine" RegExp: an object with the shape that RegExpAlloc
;;;; gives (so: no own property but lastIndex, the prototype is
;;;; %RegExp.prototype%) while exec and the flag getters of
;;;; %RegExp.prototype% are the original ones.  Nothing that these paths
;;;; skip can then be observed.

(defpackage :clairn/js/builtins-regexp
  (:use :cl :clairn/util)
  (:import-from :clairn/js/unicode #:high-surrogate-code-p #:js-whitespace-char-p
                #:low-surrogate-code-p #:surrogate-code-p)
  (:import-from :clairn/js/types #:%make-array #:*realm* #:*symbol-match* #:*symbol-match-all*
                #:*symbol-replace* #:*symbol-search* #:*symbol-species* #:*symbol-split*
                #:*symbol-to-string-tag* #:+attr-configurable+ #:+attr-default+ #:+attr-writable+
                #:+no-slots+ #:code #:intern-key #:intrinsic #:iterobj-data #:iterobj-done
                #:iterobj-kind #:iterobj-target #:js-iterator-object-p #:js-object-p #:js-regexp-p
                #:js-string-p #:key #:make-js-iterator-object #:make-js-regexp #:obj-shape
                #:obj-slots #:realm #:realm-array-shape #:realm-iterator-prototype
                #:realm-regexp-prototype #:regexp-data #:regexp-flags #:regexp-matcher
                #:regexp-source #:shape #:source)
  (:import-from :clairn/js/shapes #:add-property #:get-slot-value #:info-attrs #:info-index
                #:make-array-object #:make-holes #:make-object #:put #:put-accessor #:root-shape
                #:shape-extend #:shape-lookup)
  (:import-from :clairn/js/objects #:call1 #:call3 #:callable-p #:js-get #:js-put #:js-throw
                #:js-try)
  (:import-from :clairn/js/convert #:flat #:length-of #:norm-int #:same-value
                #:to-integer-or-infinity #:to-length #:to-object #:to-property-key #:to-string
                #:to-uint32 #:truthy)
  (:import-from :clairn/js/function #:&fn #:apply-vector #:construct-vector #:defgetter #:defnative
                #:function-name-for-key #:get-prototype-from-constructor #:make-native-constructor
                #:make-native-function #:native #:species-constructor #:throw-type-error)
  (:import-from :clairn/js/iteration #:make-iter-result)
  (:import-from :clairn/js/regex-adapter #:regex-compile-or-throw #:regex-exec #:regex-group-count
                #:regex-group-names)
  (:import-from :clairn/js/realm #:defglobal #:define-realm-initializer)
  (:import-from :clairn/js/compile-expr #:make-regexp-from-literal)
  (:import-from :clairn/js/builtins-string #:clamp-integer #:get-substitution #:index-key
                #:is-regexp #:js-substring #:make-sbuf #:regexp-create #:sbuf-add #:sbuf-add-char
                #:sbuf-result #:vpush)
  (:export #:*rx-state*))
(in-package :clairn/js/builtins-regexp)

;;; ---- flags

(defconstant +rx-d+ 1)
(defconstant +rx-g+ 2)
(defconstant +rx-i+ 4)
(defconstant +rx-m+ 8)
(defconstant +rx-s+ 16)
(defconstant +rx-u+ 32)
(defconstant +rx-v+ 64)
(defconstant +rx-y+ 128)
(defconstant +rx-legacy+ 256)
(defconstant +rx-global-or-sticky+ 130)
(defconstant +rx-unicode+ 96)

(defun rx-flag-bits (flags)
  (let ((bits 0))
    (declare (fixnum bits))
    (loop for c across (the simple-string flags)
          do (setf bits (logior bits (case c
                                       (#\d +rx-d+) (#\g +rx-g+) (#\i +rx-i+) (#\m +rx-m+)
                                       (#\s +rx-s+) (#\u +rx-u+) (#\v +rx-v+) (#\y +rx-y+)
                                       (t 0)))))
    bits))

(defvar *rx-flag-strings* (make-array 256 :initial-element nil))

(defun rx-canonical-flags (bits)
  "The value of the flags getter for the flag BITS."
  (let ((index (logand bits 255)))
    (or (svref *rx-flag-strings* index)
        (setf (svref *rx-flag-strings* index)
              (let ((chars '()))
                (loop for c across "dgimsuvy"
                      for bit = 1 then (* bit 2)
                      do (when (logtest index bit) (push c chars)))
                (coerce (nreverse chars) 'simple-string))))))

;;; ---- what a realm keeps for its regular expressions

(defvar *rx-state-counter* 0)

(defstruct (rx-state (:conc-name rxs-))
  realm
  (id (setf *rx-state-counter* (logand (1+ *rx-state-counter*) #xFFFFF)) :type fixnum)
  proto                                 ; %RegExp.prototype%
  ctor                                  ; %RegExp%
  shape                                 ; of the objects whose prototype is PROTO
  exec-fn                               ; the original RegExp.prototype.exec
  ;; the check that PROTO is as it was made
  proto-shape (keys #()) (attrs #()) (indices #()) (originals #())
  species-accessor
  match-shape match-shape-d indices-shape ; of the arrays that exec returns
  ;; the legacy static properties (RegExp.$1 ...)
  (legacy-input "")
  (legacy-subject "")
  (legacy-match nil)                    ; NIL, a match vector, or :invalid
  ;; the last flags string seen by a literal
  (literal-flags nil) (literal-bits 0))

(defvar *rx-state* nil "The RX-STATE of the realm that used one last.")

(defun rx-state-slow ()
  (setf *rx-state*
        (or (intrinsic :regexp-state)
            (error "the RegExp built-ins are not in this realm"))))

(declaim (inline rx-state))
(defun rx-state ()
  (let ((st *rx-state*))
    (if (and st (eq (rxs-realm st) *realm*))
        st
        (rx-state-slow))))

(defun rx-revalidate (st)
  "The shape of %RegExp.prototype% changed: find the checked properties again."
  (let* ((proto (rxs-proto st))
         (shape (obj-shape proto))
         (keys (rxs-keys st))
         (attrs (rxs-attrs st))
         (n (length keys))
         (indices (make-array n)))
    (dotimes (i n (progn (setf (rxs-indices st) indices
                               (rxs-proto-shape st) shape)
                         t))
      (let ((info (shape-lookup shape (svref keys i))))
        (when (or (< info 0) (/= (info-attrs info) (svref attrs i)))
          (return nil))
        (setf (svref indices i) (info-index info))))))

(defun rx-proto-pristine-p (st)
  "True when exec, the flag getters and the constructor of
%RegExp.prototype% are the original ones."
  (declare (optimize speed))
  (let ((proto (rxs-proto st)))
    (and (or (eq (obj-shape proto) (rxs-proto-shape st))
             (rx-revalidate st))
         (let ((slots (obj-slots proto))
               (indices (rxs-indices st))
               (originals (rxs-originals st)))
           (declare (simple-vector slots indices originals))
           (dotimes (i (length indices) t)
             (unless (eq (svref slots (the fixnum (svref indices i))) (svref originals i))
               (return nil)))))))

(declaim (inline rx-pristine-p))
(defun rx-pristine-p (rx st)
  (and (js-regexp-p rx)
       (eq (obj-shape rx) (rxs-shape st))
       (rx-proto-pristine-p st)))

(defun rx-species-pristine-p (st)
  (eq (get-slot-value (rxs-ctor st) *symbol-species*) (rxs-species-accessor st)))

;;; ---- creation

(defvar *regex-cache* (make-hash-table :test 'equal)
  "pattern -> alist flags -> compiled regex (which is immutable).")

(defun rx-compile (pattern flags)
  "The compiled regex of PATTERN and FLAGS, or a thrown SyntaxError."
  (let* ((entry (gethash pattern *regex-cache*))
         (hit (assoc flags entry :test #'string=)))
    (if hit
        (cdr hit)
        (let ((compiled (regex-compile-or-throw pattern flags)))
          (when (> (hash-table-count *regex-cache*) 500)
            (clrhash *regex-cache*)
            (setf entry nil))
          (when (< (length pattern) 2000)
            (setf (gethash pattern *regex-cache*) (acons flags compiled entry)))
          compiled))))

(defun rx-shape-for (proto)
  (shape-extend (root-shape proto) (key "lastIndex") +attr-writable+))

(declaim (inline rx-set-last-index))
(defun rx-set-last-index (rx value st)
  "Set(rx, \"lastIndex\", value, true) for a JS-REGEXP."
  (if (eq (obj-shape rx) (rxs-shape st))
      (setf (svref (obj-slots rx) 0) value)
      (js-put rx (key "lastIndex") value)))

(defun regexp-alloc (new-target st)
  "RegExpAlloc."
  (let* ((legacy (eq new-target (rxs-ctor st)))
         (proto (if legacy
                    (rxs-proto st)
                    (get-prototype-from-constructor new-target :regexp))))
    (make-js-regexp :shape (if (eq proto (rxs-proto st)) (rxs-shape st) (rx-shape-for proto))
                    :slots (vector :undefined)
                    :source "" :flags "" :matcher nil
                    :data (logior (if legacy +rx-legacy+ 0) (ash (rxs-id st) 9)))))

(defun regexp-initialize (rx pattern flags st)
  "RegExpInitialize."
  (let* ((p (if (eq pattern :undefined) "" (to-string pattern)))
         (f (if (eq flags :undefined) "" (to-string flags)))
         (compiled (rx-compile p f)))
    (setf (regexp-source rx) p
          (regexp-flags rx) f
          (regexp-matcher rx) compiled
          (regexp-data rx) (logior (rx-flag-bits f) (logandc2 (regexp-data rx) 255)))
    (rx-set-last-index rx 0 st)
    rx))

(defun regexp-create (pattern flags)
  "RegExpCreate."
  (let ((st (rx-state)))
    (regexp-initialize (regexp-alloc (rxs-ctor st) st) pattern flags st)))

(defun make-regexp-from-literal (pattern flags compiled)
  "The value of a regular expression literal: a new object for COMPILED."
  (let ((st (rx-state)))
    (unless (eq flags (rxs-literal-flags st))
      (setf (rxs-literal-bits st) (logior (rx-flag-bits flags) +rx-legacy+ (ash (rxs-id st) 9))
            (rxs-literal-flags st) flags))
    (make-js-regexp :shape (rxs-shape st) :slots (vector 0)
                    :source pattern :flags flags :matcher compiled
                    :data (rxs-literal-bits st))))

;;; ---- matching

(defun advance-string-index (s index unicode)
  "AdvanceStringIndex.  INDEX is any non-negative integer."
  (declare (simple-string s))
  (if (and unicode
           (< (1+ index) (length s))
           (high-surrogate-code-p (char-code (schar s index)))
           (low-surrogate-code-p (char-code (schar s (1+ index)))))
      (+ index 2)
      (+ index 1)))

(declaim (inline rx-note-match))
(defun rx-note-match (st rx s m)
  "Update the legacy static properties after the successful match M."
  (if (logtest (the fixnum (regexp-data rx)) +rx-legacy+)
      (setf (rxs-legacy-input st) s
            (rxs-legacy-subject st) s
            (rxs-legacy-match st) m)
      (setf (rxs-legacy-match st) :invalid)))

(defun rx-builtin-exec-raw (rx s)
  "RegExpBuiltinExec up to the creation of the result: NIL or the vector of
the positions of the groups."
  (declare (optimize speed) (simple-string s))
  (let* ((st (rx-state))
         (value (svref (obj-slots rx) 0))
         (last-index (if (typep value 'fixnum)
                         (if (< value 0) 0 value)
                         (to-length value)))
         (bits (regexp-data rx))
         (global-or-sticky (logtest (the fixnum bits) +rx-global-or-sticky+)))
    (declare (fixnum bits))
    (unless global-or-sticky (setf last-index 0))
    (cond ((> last-index (length s))
           (when global-or-sticky (rx-set-last-index rx 0 st))
           nil)
          (t
           (let ((m (regex-exec (regexp-matcher rx) s last-index (logtest bits +rx-y+))))
             (cond ((null m)
                    (when global-or-sticky (rx-set-last-index rx 0 st))
                    nil)
                   (t
                    (when global-or-sticky
                      (rx-set-last-index rx (svref m 1) st))
                    (rx-note-match st rx s m)
                    m)))))))

(defun rx-groups-object (names values)
  "The groups object: for each name of NAMES (see REGEX-GROUP-NAMES) the
element of VALUES of the group that took part."
  (let ((o (make-object :null)))
    (dolist (entry names o)
      (let ((value :undefined))
        (dolist (i (cdr entry))
          (let ((v (svref values i)))
            (unless (eq v :undefined)
              (setf value v)
              (return))))
        (add-property o (intern-key (car entry)) value +attr-default+)))))

(defun rx-match-array (rx s m)
  "The result of exec for the match M of RX in S."
  (declare (simple-string s) (simple-vector m))
  (let* ((st (rx-state))
         (count (ash (length m) -1))
         (elements (make-array count))
         (names (regex-group-names (regexp-matcher rx)))
         (has-indices (logtest (the fixnum (regexp-data rx)) +rx-d+)))
    (dotimes (i count)
      (let ((a (svref m (* 2 i))))
        (setf (svref elements i)
              (if (< a 0) :undefined (js-substring s a (svref m (1+ (* 2 i))))))))
    (let ((groups (if names (rx-groups-object names elements) :undefined)))
      (if has-indices
          (let ((pairs (make-array count)))
            (dotimes (i count)
              (let ((a (svref m (* 2 i))))
                (setf (svref pairs i)
                      (if (< a 0)
                          :undefined
                          (make-array-object 2 (vector a (svref m (1+ (* 2 i)))))))))
            (%make-array (rxs-match-shape-d st)
                         (vector (svref m 0) s groups
                                 (%make-array (rxs-indices-shape st)
                                              (vector (if names
                                                          (rx-groups-object names pairs)
                                                          :undefined))
                                              pairs count))
                         elements count))
          (%make-array (rxs-match-shape st) (vector (svref m 0) s groups) elements count)))))

(defun regexp-builtin-exec (rx s)
  "RegExpBuiltinExec: an Array or null."
  (let ((m (rx-builtin-exec-raw rx s)))
    (if m (rx-match-array rx s m) :null)))

(defun regexp-exec-using (rx s exec)
  "RegExpExec once the property exec of RX has been read as EXEC."
  (cond ((and (js-regexp-p rx) (eq exec (rxs-exec-fn (rx-state))))
         (regexp-builtin-exec rx s))
        ((callable-p exec)
         (let ((result (call1 exec rx s)))
           (unless (or (js-object-p result) (eq result :null))
             (throw-type-error "The result of a RegExp exec method must be an object or null"))
           result))
        ((js-regexp-p rx) (regexp-builtin-exec rx s))
        (t (throw-type-error "RegExp.prototype.exec called on an object that is not a RegExp"))))

(defun regexp-exec (rx s)
  "RegExpExec."
  (regexp-exec-using rx s (js-get rx (key "exec"))))

(defun require-regexp-object (this name)
  (unless (js-object-p this)
    (throw-type-error "RegExp.prototype.~A called on a value that is not an object" name)))

;;; ---- Symbol.replace

(defun rx-apply-replacer (replacer s m ncaps names)
  "Call the function REPLACER for the match M of S: a simple string."
  (declare (simple-string s) (simple-vector m))
  (let* ((position (svref m 0))
         (matched (js-substring s position (svref m 1))))
    (to-string
     (if (and (= ncaps 0) (null names))
         (call3 replacer :undefined matched position s)
         (let ((args (make-array (+ ncaps 3 (if names 1 0)))))
           (setf (svref args 0) matched)
           (loop for i from 1 to ncaps
                 do (let ((a (svref m (* 2 i))))
                      (setf (svref args i)
                            (if (< a 0) :undefined (js-substring s a (svref m (1+ (* 2 i))))))))
           (setf (svref args (+ ncaps 1)) position
                 (svref args (+ ncaps 2)) s)
           (when names
             (setf (svref args (+ ncaps 3)) (rx-groups-object names args)))
           (apply-vector replacer :undefined args))))))

(defun rx-replace-fast (rx s replace-value functional st)
  "RegExp.prototype[Symbol.replace] for a pristine RX."
  (declare (simple-string s))
  (let* ((bits (regexp-data rx))
         (global (logtest bits +rx-g+))
         (sticky (logtest bits +rx-y+))
         (unicode (logtest bits +rx-unicode+))
         (matcher (regexp-matcher rx))
         (n (length s))
         (ncaps (regex-group-count matcher))
         (names (regex-group-names matcher))
         (plain (and (not functional) (not (find #\$ (the simple-string replace-value)))))
         (buf nil)
         (next-pos 0)
         (current nil)
         (collected '())
         (cap-fn (lambda (i)
                   (let ((a (svref current (* 2 i))))
                     (if (< a 0)
                         (values nil 0 0)
                         (values s a (svref current (1+ (* 2 i))))))))
         (named-fn (and names
                        (lambda (name)
                          (dolist (i (cdr (assoc name names :test #'string=))
                                     (values nil 0 0))
                            (let ((a (svref current (* 2 i))))
                              (when (>= a 0)
                                (return (values s a (svref current (1+ (* 2 i))))))))))))
    (declare (fixnum bits n next-pos))
    (flet ((substitute-match (m)
             (declare (simple-vector m))
             (let ((position (svref m 0))
                   (end (svref m 1)))
               (declare (fixnum position end))
               (when (null buf) (setf buf (make-sbuf (+ n 16))))
               (when (>= position next-pos)
                 (sbuf-add buf s next-pos position)
                 (cond (plain (sbuf-add buf replace-value))
                       (t (setf current m)
                          (get-substitution buf replace-value s position end s position end
                                            ncaps cap-fn named-fn)))
                 (setf next-pos end)))))
      (cond
        (global
         (rx-set-last-index rx 0 st)
         (let ((pos 0) (last nil))
           (declare (fixnum pos))
           (loop
             (when (> pos n) (return))
             (let ((m (regex-exec matcher s pos sticky)))
               (when (null m) (return))
               (setf last m)
               (if functional (push m collected) (substitute-match m))
               (let ((e (svref m 1)))
                 (declare (fixnum e))
                 (setf pos (if (= e (the fixnum (svref m 0)))
                               (advance-string-index s e unicode)
                               e)))))
           (when last (rx-note-match st rx s last))))
        (t
         (let ((m (rx-builtin-exec-raw rx s)))
           (when m
             (if functional (push m collected) (substitute-match m))))))
      (when functional
        ;; every match was found before the first call of the function
        (dolist (m (nreverse collected))
          (let ((replacement (rx-apply-replacer replace-value s m ncaps names))
                (position (svref m 0)))
            (declare (fixnum position))
            (when (null buf) (setf buf (make-sbuf (+ n 16))))
            (when (>= position next-pos)
              (sbuf-add buf s next-pos position)
              (sbuf-add buf replacement)
              (setf next-pos (svref m 1))))))
      (cond ((null buf) s)
            (t (when (< next-pos n) (sbuf-add buf s next-pos n))
               (sbuf-result buf))))))

(defun rx-replace-generic (rx s replace-value functional)
  (declare (simple-string s))
  (let* ((n (length s))
         (flags (to-string (js-get rx (key "flags"))))
         (global (and (find #\g flags) t))
         (unicode (and global (or (find #\u flags) (find #\v flags)) t))
         (results '()))
    (when global (js-put rx (key "lastIndex") 0))
    (loop
      (let ((result (regexp-exec rx s)))
        (when (eq result :null) (return))
        (push result results)
        (unless global (return))
        (let ((match-str (to-string (js-get result 0))))
          (when (= (length match-str) 0)
            (let ((this-index (to-length (js-get rx (key "lastIndex")))))
              (js-put rx (key "lastIndex")
                      (norm-int (advance-string-index s this-index unicode))))))))
    (let ((buf (make-sbuf (+ n 16)))
          (next-pos 0))
      (dolist (result (nreverse results))
        (let* ((ncaps (max 0 (1- (length-of result))))
               (matched (to-string (js-get result 0)))
               (match-length (length matched))
               (position (clamp-integer (to-integer-or-infinity (js-get result (key "index")))
                                        0 n))
               (captures (make-array (1+ ncaps))))
          (loop for i from 1 to ncaps
                do (let ((c (js-get result (index-key i))))
                     (setf (svref captures i) (if (eq c :undefined) c (to-string c)))))
          (let* ((named (js-get result (key "groups")))
                 (replacement
                   (if functional
                       (let ((args (make-array (+ ncaps 3 (if (eq named :undefined) 0 1)))))
                         (replace args captures :start1 1 :start2 1)
                         (setf (svref args 0) matched
                               (svref args (+ ncaps 1)) position
                               (svref args (+ ncaps 2)) s)
                         (unless (eq named :undefined)
                           (setf (svref args (+ ncaps 3)) named))
                         (to-string (apply-vector replace-value :undefined args)))
                       (let ((named (if (eq named :undefined) nil (to-object named)))
                             (tmp (make-sbuf)))
                         (get-substitution
                          tmp replace-value s position (min n (+ position match-length))
                          matched 0 match-length ncaps
                          (lambda (i)
                            (let ((c (svref captures i)))
                              (if (eq c :undefined)
                                  (values nil 0 0)
                                  (values c 0 (length c)))))
                          (and named
                               (lambda (name)
                                 (let ((c (js-get named (to-property-key name))))
                                   (if (eq c :undefined)
                                       (values nil 0 0)
                                       (let ((c (to-string c)))
                                         (values c 0 (length c))))))))
                         (sbuf-result tmp)))))
            (when (>= position next-pos)
              (sbuf-add buf s next-pos position)
              (sbuf-add buf replacement)
              (setf next-pos (+ position match-length))))))
      (if (>= next-pos n)
          (sbuf-result buf)
          (progn (sbuf-add buf s next-pos n)
                 (sbuf-result buf))))))

;;; ---- Symbol.match, Symbol.search

(defun rx-match-all-fast (rx s st)
  "The global case of RegExp.prototype[Symbol.match] for a pristine RX."
  (declare (simple-string s))
  (let* ((bits (regexp-data rx))
         (sticky (logtest bits +rx-y+))
         (unicode (logtest bits +rx-unicode+))
         (matcher (regexp-matcher rx))
         (n (length s))
         (v (make-holes 8)) (count 0) (pos 0) (last nil))
    (declare (fixnum bits n count pos) (simple-vector v))
    (rx-set-last-index rx 0 st)
    (loop
      (when (> pos n) (return))
      (let ((m (regex-exec matcher s pos sticky)))
        (when (null m) (return))
        (setf last m)
        (let ((b (svref m 0)) (e (svref m 1)))
          (declare (fixnum b e))
          (vpush (js-substring s b e) v count)
          (setf pos (if (= e b) (advance-string-index s e unicode) e)))))
    (cond ((null last) :null)
          (t (rx-note-match st rx s last)
             (make-array-object count v)))))

(defun rx-match-generic (rx s)
  (declare (simple-string s))
  (let ((flags (to-string (js-get rx (key "flags")))))
    (if (not (find #\g flags))
        (regexp-exec rx s)
        (let ((unicode (and (or (find #\u flags) (find #\v flags)) t))
              (v (make-holes 8)) (count 0))
          (js-put rx (key "lastIndex") 0)
          (loop
            (let ((result (regexp-exec rx s)))
              (when (eq result :null)
                (return (if (= count 0) :null (make-array-object count v))))
              (let ((match-str (to-string (js-get result 0))))
                (vpush match-str v count)
                (when (= (length match-str) 0)
                  (let ((this-index (to-length (js-get rx (key "lastIndex")))))
                    (js-put rx (key "lastIndex")
                            (norm-int (advance-string-index s this-index unicode))))))))))))

(defun rx-search-generic (rx s)
  (let ((previous (js-get rx (key "lastIndex"))))
    (unless (same-value previous 0)
      (js-put rx (key "lastIndex") 0))
    (let ((result (regexp-exec rx s))
          (current (js-get rx (key "lastIndex"))))
      (unless (same-value current previous)
        (js-put rx (key "lastIndex") previous))
      (if (eq result :null)
          -1
          (js-get result (key "index"))))))

;;; ---- Symbol.split

(defun rx-split-fast (rx s limit st)
  "RegExp.prototype[Symbol.split] for a pristine RX: the matches are
searched instead of being tried at each position with a sticky copy."
  (declare (simple-string s))
  (let* ((bits (regexp-data rx))
         (unicode (logtest bits +rx-unicode+))
         (matcher (regexp-matcher rx))
         (ngroups (regex-group-count matcher))
         (n (length s))
         (lim (if (eq limit :undefined) 4294967295 (to-uint32 limit))))
    (declare (fixnum bits n ngroups))
    (cond ((= lim 0) (make-array-object 0 nil))
          ((= n 0)
           (if (regex-exec matcher s 0 t)
               (make-array-object 0 nil)
               (make-array-object 1 (vector s))))
          (t
           (let ((v (make-holes 8)) (count 0) (p 0) (q 0) (last nil))
             (declare (fixnum count p q) (simple-vector v))
             (block scan
               (loop
                 (when (>= q n) (return))
                 (let ((m (regex-exec matcher s q nil)))
                   (when (null m) (return))
                   (let ((start (svref m 0))
                         (e (min (the fixnum (svref m 1)) n)))
                     (declare (fixnum start e))
                     (cond ((>= start n) (return))
                           ((< start q)
                            ;; the search went back to the start of a surrogate pair
                            (setf q (advance-string-index s q unicode)))
                           ((= e p) (setf q (advance-string-index s start unicode)))
                           (t
                            (setf last m)
                            (vpush (js-substring s p start) v count)
                            (when (= count lim) (return-from scan))
                            (setf p e)
                            (loop for i from 1 to ngroups
                                  do (let ((a (svref m (* 2 i))))
                                       (vpush (if (< a 0)
                                                  :undefined
                                                  (js-substring s a (svref m (1+ (* 2 i)))))
                                              v count)
                                       (when (= count lim) (return-from scan))))
                            (setf q p))))))
               (vpush (js-substring s p n) v count))
             (when last (rx-note-match st rx s last))
             (make-array-object count v))))))

(defun rx-split-generic (rx s limit)
  (declare (simple-string s))
  (let* ((st (rx-state))
         (c (species-constructor rx (rxs-ctor st)))
         (flags (to-string (js-get rx (key "flags"))))
         (unicode (and (or (find #\u flags) (find #\v flags)) t))
         (new-flags (if (find #\y flags) flags (concatenate 'simple-string flags "y")))
         (splitter (construct-vector c (vector rx new-flags)))
         (lim (if (eq limit :undefined) 4294967295 (to-uint32 limit)))
         (size (length s))
         (v (make-holes 8)) (count 0))
    (cond ((= lim 0) (make-array-object 0 nil))
          ((= size 0)
           (if (eq (regexp-exec splitter s) :null)
               (make-array-object 1 (vector s))
               (make-array-object 0 nil)))
          (t
           (let ((p 0) (q 0))
             (block scan
               (loop
                 (when (>= q size) (return))
                 (js-put splitter (key "lastIndex") q)
                 (let ((z (regexp-exec splitter s)))
                   (if (eq z :null)
                       (setf q (advance-string-index s q unicode))
                       (let ((e (min (to-length (js-get splitter (key "lastIndex"))) size)))
                         (if (= e p)
                             (setf q (advance-string-index s q unicode))
                             (progn
                               (vpush (js-substring s p q) v count)
                               (when (= count lim) (return-from scan))
                               (setf p e)
                               (let ((ncaps (max 0 (1- (length-of z)))))
                                 (loop for i from 1 to ncaps
                                       do (vpush (js-get z (index-key i)) v count)
                                          (when (= count lim) (return-from scan))))
                               (setf q p)))))))
               (vpush (js-substring s p size) v count))
             (make-array-object count v))))))

;;; ---- Symbol.matchAll and the RegExp String Iterator

(defun make-regexp-string-iterator (matcher s global unicode)
  (make-js-iterator-object :shape (root-shape (intrinsic :regexp-string-iterator-prototype))
                           :slots +no-slots+
                           :kind :regexp-string :target matcher
                           :data (list s global unicode)))

(defun regexp-string-iterator-next (iterator)
  (unless (and (js-iterator-object-p iterator) (eq (iterobj-kind iterator) :regexp-string))
    (throw-type-error "next method called on an object that is not a RegExp String Iterator"))
  (if (iterobj-done iterator)
      (make-iter-result :undefined t)
      (destructuring-bind (s global unicode) (iterobj-data iterator)
        (let* ((rx (iterobj-target iterator))
               (match (js-try (regexp-exec rx s)
                              (e) (progn (setf (iterobj-done iterator) t) (js-throw e)))))
          (cond ((eq match :null)
                 (setf (iterobj-done iterator) t)
                 (make-iter-result :undefined t))
                ((not global)
                 (setf (iterobj-done iterator) t)
                 (make-iter-result match nil))
                (t
                 (js-try
                  (let ((match-str (to-string (js-get match 0))))
                    (when (= (length match-str) 0)
                      (let ((this-index (to-length (js-get rx (key "lastIndex")))))
                        (js-put rx (key "lastIndex")
                                (norm-int (advance-string-index s this-index unicode))))))
                  (e) (progn (setf (iterobj-done iterator) t) (js-throw e)))
                 (make-iter-result match nil)))))))

(defun rx-match-all (rx s)
  (let* ((st (rx-state))
         (c (species-constructor rx (rxs-ctor st)))
         (flags (to-string (js-get rx (key "flags"))))
         (matcher (construct-vector c (vector rx flags)))
         (last-index (to-length (js-get rx (key "lastIndex")))))
    (js-put matcher (key "lastIndex") (norm-int last-index))
    (make-regexp-string-iterator matcher s
                                 (and (find #\g flags) t)
                                 (and (or (find #\u flags) (find #\v flags)) t))))

;;; ---- source

(defun escape-regexp-pattern (source)
  "EscapeRegExpPattern: SOURCE as it can stand between the slashes of a literal."
  (declare (simple-string source))
  (cond ((= (length source) 0) "(?:)")
        ((not (find-if (lambda (c)
                         (or (char= c #\/) (member (char-code c) '(10 13 #x2028 #x2029))))
                       source))
         source)
        (t
         (let ((buf (make-sbuf (+ (length source) 8)))
               (escaped nil)
               (in-class nil))
           (loop for c across source
                 do (let ((code (char-code c)))
                      (cond ((or (= code 10) (= code 13) (= code #x2028) (= code #x2029))
                             (unless escaped (sbuf-add-char buf #\\))
                             (sbuf-add buf (case code
                                             (10 "n") (13 "r") (#x2028 "u2028") (t "u2029")))
                             (setf escaped nil))
                            (escaped (sbuf-add-char buf c) (setf escaped nil))
                            ((char= c #\\) (sbuf-add-char buf c) (setf escaped t))
                            ((char= c #\[) (sbuf-add-char buf c) (setf in-class t))
                            ((char= c #\]) (sbuf-add-char buf c) (setf in-class nil))
                            ((and (char= c #\/) (not in-class))
                             (sbuf-add-char buf #\\)
                             (sbuf-add-char buf c))
                            (t (sbuf-add-char buf c)))))
           (sbuf-result buf)))))

;;; ---- RegExp.escape

(defun regexp-escape (s)
  (declare (simple-string s))
  (let ((buf (make-sbuf (+ (length s) 8)))
        (n (length s)))
    (flet ((hex (code digits)
             (loop for shift from (* 4 (1- digits)) downto 0 by 4
                   do (sbuf-add-char buf (char "0123456789abcdef"
                                               (logand (ash code (- shift)) 15))))))
      (dotimes (i n)
        (let* ((c (schar s i))
               (code (char-code c)))
          (cond ((and (= i 0)
                      (or (char<= #\0 c #\9) (char<= #\a c #\z) (char<= #\A c #\Z)))
                 (sbuf-add buf "\\x")
                 (hex code 2))
                ((find c "^$\\.*+?()[]{}|/")
                 (sbuf-add-char buf #\\)
                 (sbuf-add-char buf c))
                ((<= 9 code 13)
                 (sbuf-add-char buf #\\)
                 (sbuf-add-char buf (char "tnvfr" (- code 9))))
                ((or (find c ",-=<>#&!%:;@~'`\"")
                     (js-whitespace-char-p c)
                     (and (surrogate-code-p code)
                          ;; half of a pair stays as it is
                          (not (if (high-surrogate-code-p code)
                                   (and (< (1+ i) n)
                                        (low-surrogate-code-p (char-code (schar s (1+ i)))))
                                   (and (> i 0)
                                        (high-surrogate-code-p
                                         (char-code (schar s (1- i)))))))))
                 (cond ((<= code #xFF) (sbuf-add buf "\\x") (hex code 2))
                       (t (sbuf-add buf "\\u") (hex code 4))))
                (t (sbuf-add-char buf c))))))
    (sbuf-result buf)))

;;; ---- the legacy static properties

(defun rx-legacy-value (st kind)
  (let ((m (rxs-legacy-match st))
        (s (rxs-legacy-subject st)))
    (when (eq m :invalid)
      (throw-type-error "The legacy static properties of RegExp are not available after a match by a RegExp of a subclass"))
    (cond ((eq kind :input) (rxs-legacy-input st))
          ((null m) "")
          (t
           (let ((count (ash (length m) -1)))
             (flet ((group (i)
                      (if (and (< i count) (>= (svref m (* 2 i)) 0))
                          (js-substring s (svref m (* 2 i)) (svref m (1+ (* 2 i))))
                          "")))
               (case kind
                 (:last-match (group 0))
                 (:last-paren (if (> count 1) (group (1- count)) ""))
                 (:left-context (js-substring s 0 (svref m 0)))
                 (:right-context (js-substring s (svref m 1) (length s)))
                 (t (group kind)))))))))

(defun init-regexp-legacy (ctor st)
  (flet ((check (this)
           (unless (eq this ctor)
             (throw-type-error "The legacy static properties of RegExp need RegExp itself as receiver")))
         (define (name getter setter)
           (put-accessor ctor name
                         (make-native-function (function-name-for-key name "get") 0 getter)
                         (and setter
                              (make-native-function (function-name-for-key name "set") 1 setter)))))
    (let ((input-setter (native (this value)
                          (check this)
                          (setf (rxs-legacy-input st) (to-string value))
                          :undefined)))
      (dolist (entry '(("input" :input t) ("$_" :input t)
                       ("lastMatch" :last-match) ("$&" :last-match)
                       ("lastParen" :last-paren) ("$+" :last-paren)
                       ("leftContext" :left-context) ("$`" :left-context)
                       ("rightContext" :right-context) ("$'" :right-context)
                       ("$1" 1) ("$2" 2) ("$3" 3) ("$4" 4) ("$5" 5) ("$6" 6) ("$7" 7)
                       ("$8" 8) ("$9" 9)))
        (let ((kind (second entry)))
          (define (first entry)
                  (native (this) (check this) (rx-legacy-value st kind))
                  (and (third entry) input-setter)))))))

;;; ---- RegExp.prototype

(defun init-regexp-getters (proto st)
  (flet ((flag-getter (name bit)
           (put-accessor proto name
                         (make-native-function
                          (function-name-for-key name "get") 0
                          (native (this)
                            (cond ((js-regexp-p this)
                                   (logtest (the fixnum (regexp-data this)) bit))
                                  ((eq this proto) :undefined)
                                  (t (let ((*realm* (rxs-realm st)))
                                       (throw-type-error "RegExp.prototype.~A getter called on a value that is not a RegExp" name))))))
                         nil)))
    (flag-getter "dotAll" +rx-s+)
    (flag-getter "global" +rx-g+)
    (flag-getter "hasIndices" +rx-d+)
    (flag-getter "ignoreCase" +rx-i+)
    (flag-getter "multiline" +rx-m+)
    (flag-getter "sticky" +rx-y+)
    (flag-getter "unicode" +rx-u+)
    (flag-getter "unicodeSets" +rx-v+))
  (defgetter proto "flags" (this)
    (require-regexp-object this "flags")
    (if (rx-pristine-p this st)
        (rx-canonical-flags (regexp-data this))
        (let ((chars '()))
          (macrolet ((flag (name char)
                       `(when (truthy (js-get this (key ,name))) (push ,char chars))))
            (flag "hasIndices" #\d)
            (flag "global" #\g)
            (flag "ignoreCase" #\i)
            (flag "multiline" #\m)
            (flag "dotAll" #\s)
            (flag "unicode" #\u)
            (flag "unicodeSets" #\v)
            (flag "sticky" #\y))
          (coerce (nreverse chars) 'simple-string))))
  (defgetter proto "source" (this)
    (cond ((js-regexp-p this) (escape-regexp-pattern (regexp-source this)))
          ((eq this proto) "(?:)")
          (t (let ((*realm* (rxs-realm st)))
               (throw-type-error "RegExp.prototype.source getter called on a value that is not a RegExp"))))))

(defun init-regexp-methods (proto st)
  (setf (rxs-exec-fn st)
        (defnative proto "exec" 1 (this string)
          (unless (js-regexp-p this)
            (throw-type-error "RegExp.prototype.exec called on a value that is not a RegExp"))
          (regexp-builtin-exec this (to-string string))))
  (defnative proto "test" 1 (this string)
    (require-regexp-object this "test")
    (let ((s (to-string string))
          (exec (js-get this (key "exec"))))
      (if (and (eq exec (rxs-exec-fn st)) (js-regexp-p this))
          (and (rx-builtin-exec-raw this s) t)
          (not (eq (regexp-exec-using this s exec) :null)))))
  (defnative proto "toString" 0 (this)
    (require-regexp-object this "toString")
    (let ((pattern (to-string (js-get this (key "source"))))
          (flags (to-string (js-get this (key "flags")))))
      (concatenate 'simple-string "/" pattern "/" flags)))
  (defnative proto "compile" 2 (this pattern flags)
    (unless (js-regexp-p this)
      (throw-type-error "RegExp.prototype.compile called on a value that is not a RegExp"))
    (unless (= (ash (the fixnum (regexp-data this)) -9) (rxs-id st))
      (let ((*realm* (rxs-realm st)))
        (throw-type-error "RegExp.prototype.compile cannot be used on a RegExp of another realm")))
    (unless (logtest (the fixnum (regexp-data this)) +rx-legacy+)
      (throw-type-error "RegExp.prototype.compile cannot be used on an instance of a subclass of RegExp"))
    (cond ((js-regexp-p pattern)
           (unless (eq flags :undefined)
             (throw-type-error "RegExp.prototype.compile: flags given with a RegExp"))
           (regexp-initialize this (regexp-source pattern) (regexp-flags pattern) st))
          (t (regexp-initialize this pattern flags st)))))

(defun init-regexp-symbol-methods (proto st)
  (defnative proto *symbol-match* 1 (this string)
    (require-regexp-object this "[Symbol.match]")
    (let ((s (to-string string)))
      (if (and (rx-pristine-p this st)
               (logtest (the fixnum (regexp-data this)) +rx-g+))
          (rx-match-all-fast this s st)
          (rx-match-generic this s))))
  (defnative proto *symbol-match-all* 1 (this string)
    (require-regexp-object this "[Symbol.matchAll]")
    (rx-match-all this (to-string string)))
  (defnative proto *symbol-replace* 2 (this string replace-value)
    (require-regexp-object this "[Symbol.replace]")
    (let* ((s (to-string string))
           (functional (callable-p replace-value))
           (replace-value (if functional replace-value (to-string replace-value))))
      (if (and (rx-pristine-p this st)
               (or (logtest (the fixnum (regexp-data this)) +rx-g+)
                   (typep (svref (obj-slots this) 0) 'fixnum)))
          (rx-replace-fast this s replace-value functional st)
          (rx-replace-generic this s replace-value functional))))
  (defnative proto *symbol-search* 1 (this string)
    (require-regexp-object this "[Symbol.search]")
    (let ((s (to-string string)))
      (if (rx-pristine-p this st)
          (let ((m (regex-exec (regexp-matcher this) s 0
                               (logtest (the fixnum (regexp-data this)) +rx-y+))))
            (cond (m (rx-note-match st this s m)
                     (svref m 0))
                  (t -1)))
          (rx-search-generic this s))))
  (defnative proto *symbol-split* 2 (this string limit)
    (require-regexp-object this "[Symbol.split]")
    (let ((s (to-string string)))
      (if (and (rx-pristine-p this st) (rx-species-pristine-p st))
          (rx-split-fast this s limit st)
          (rx-split-generic this s limit)))))

(define-realm-initializer init-regexp (realm)
  (let* ((proto (realm-regexp-prototype realm))
         (st (make-rx-state :realm realm :proto proto))
         (ctor (make-native-constructor
                "RegExp" 2
                (native (new-target pattern flags &fn fn)
                  (let* ((pattern-is-regexp (is-regexp pattern))
                         (called (eq new-target :undefined))
                         (new-target (if called fn new-target)))
                    (if (and called pattern-is-regexp (eq flags :undefined)
                             (eq (js-get pattern (key "constructor")) new-target))
                        pattern
                        (multiple-value-bind (p f)
                            (cond ((js-regexp-p pattern)
                                   (values (regexp-source pattern)
                                           (if (eq flags :undefined)
                                               (regexp-flags pattern)
                                               flags)))
                                  (pattern-is-regexp
                                   (let ((p (js-get pattern (key "source"))))
                                     (values p (if (eq flags :undefined)
                                                   (js-get pattern (key "flags"))
                                                   flags))))
                                  (t (values pattern flags)))
                          (regexp-initialize (regexp-alloc new-target st) p f st)))))
                proto)))
    (setf (rxs-ctor st) ctor
          (rxs-shape st) (rx-shape-for proto)
          (intrinsic :regexp-state realm) st
          (intrinsic :regexp realm) ctor)
    (defglobal "RegExp" ctor)
    (defgetter ctor *symbol-species* (this) this)
    (defnative ctor "escape" 1 (this string)
      (unless (js-string-p string)
        (throw-type-error "RegExp.escape requires a string"))
      (regexp-escape (flat string)))
    (setf (rxs-species-accessor st) (get-slot-value ctor *symbol-species*))
    (init-regexp-legacy ctor st)
    (init-regexp-getters proto st)
    (init-regexp-methods proto st)
    (init-regexp-symbol-methods proto st)
    ;; the shapes of the results of exec
    (let* ((s1 (shape-extend (realm-array-shape realm) (key "index") +attr-default+))
           (s2 (shape-extend s1 (key "input") +attr-default+))
           (s3 (shape-extend s2 (key "groups") +attr-default+)))
      (setf (rxs-match-shape st) s3
            (rxs-match-shape-d st) (shape-extend s3 (key "indices") +attr-default+)
            (rxs-indices-shape st) (shape-extend (realm-array-shape realm) (key "groups")
                                                 +attr-default+)))
    ;; what the fast paths check
    (let ((keys (vector (key "exec") (key "flags") (key "hasIndices") (key "global")
                        (key "ignoreCase") (key "multiline") (key "dotAll") (key "unicode")
                        (key "unicodeSets") (key "sticky") (key "constructor")))
          (shape (obj-shape proto)))
      (setf (rxs-keys st) keys
            (rxs-attrs st) (map 'vector (lambda (k) (info-attrs (shape-lookup shape k))) keys)
            (rxs-originals st) (map 'vector (lambda (k) (get-slot-value proto k)) keys))
      (rx-revalidate st))
    ;; %RegExpStringIteratorPrototype%
    (let ((iterator-proto (make-object (realm-iterator-prototype realm))))
      (setf (intrinsic :regexp-string-iterator-prototype realm) iterator-proto)
      (defnative iterator-proto "next" 0 (this) (regexp-string-iterator-next this))
      (put iterator-proto *symbol-to-string-tag* "RegExp String Iterator" +attr-configurable+))))
