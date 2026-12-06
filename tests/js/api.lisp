;;;; Tests of the embedding API and of modules.

(defpackage :clairn-tests/js/api
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn/js #:call-function #:catching-js-exceptions #:construct #:define-accessor
                          #:define-host-class #:define-method #:delete-property #:evaluate
                          #:evaluate-module #:exception-location #:global-object #:has-property-p
                          #:host-class-constructor #:host-class-prototype #:host-instance-p
                          #:host-object-data #:interrupt-hook #:invoke-method #:js-array-to-list
                          #:js-condition #:js-condition-message #:js-condition-value #:js-string
                          #:lisp-string #:make-host-object #:make-js-array #:make-js-object
                          #:make-realm #:module-loader #:own-property-names #:property #:realm-hook
                          #:run-jobs #:step-budget #:throw-js-error #:type-of-value
                          #:value-to-number #:with-realm)
  (:import-from :clairn/js/float))

(in-package :clairn-tests/js/api)

(defmacro with-fresh-realm ((realm) &body body)
  `(let ((,realm (make-realm)))
     (with-realm (,realm) ,@body)))

(deftest api-evaluate-and-values
  (with-fresh-realm (realm)
    (is-equal 3 (evaluate "1 + 2"))
    (is-equal "aé😀" (lisp-string (evaluate "'a' + 'é' + '\\u{1F600}'")))
    (is-equal 2 (length (js-string (string (code-char #x1F600)))))
    (is (eq :undefined (evaluate "void 0")))
    (is (eq :null (evaluate "null")))
    (is (eq t (evaluate "1 < 2")))
    (is (eq nil (evaluate "1 > 2")))
    (is-equal 1.5d0 (evaluate "3 / 2"))
    (is-equal :function (type-of-value (evaluate "(function(){})")))))

(deftest api-properties-and-calls
  (with-fresh-realm (realm)
    (let ((o (evaluate "({a: 1, add(x, y) { return x + y + this.a }})")))
      (is-equal 1 (property o "a"))
      (setf (property o "b") (js-string "hi"))
      (is-equal "hi" (lisp-string (evaluate "globalThis.o = 0, 'hi'")))
      (is (has-property-p o "b"))
      (is-equal '("a" "add" "b") (own-property-names o))
      (is-equal 6 (invoke-method o "add" 2 3))
      ;; this.a is undefined there: 2 + 3 + undefined is NaN
      (is (clairn/js/float::nan-p (call-function (property o "add") (make-js-object) 2 3)))
      (is (delete-property o "b"))
      (is (not (has-property-p o "b"))))
    (is-equal '(1 2 3) (js-array-to-list (evaluate "[1, 2, 3]")))
    (setf (property (global-object realm) "xs") (make-js-array '(4 5 6)))
    (is-equal 15 (evaluate "xs.reduce(function (a, b) { return a + b }, 0)"))
    (is-equal 2 (property (construct (evaluate "(function (n) { this.n = n })") 2) "n"))))

(deftest api-native-functions-and-errors
  (with-fresh-realm (realm)
    (let ((global (global-object realm)))
      (define-method global "twice" 1
        (lambda (this args) (declare (ignore this)) (* 2 (value-to-number (svref args 0)))))
      (define-method global "fail" 0
        (lambda (this args) (declare (ignore this args)) (throw-js-error :range-error "bad ~D" 7)))
      (is-equal 42 (evaluate "twice(21)"))
      (is-equal "RangeError: bad 7"
                (lisp-string (evaluate "try { fail() } catch (e) { e.name + ': ' + e.message }")))
      (is-equal "caught 5"
                (catching-js-exceptions ((evaluate "throw 5"))
                  (lambda (v) (format nil "caught ~A" v))))))
  (let ((realm (make-realm)))
    (is-equal "TypeError: x is not a function"
              (handler-case (with-realm (realm) (evaluate "var x = 1; x()"))
                (js-condition (c) (js-condition-message c))))))

(defun thrown-location (text)
  "(line column name) where evaluating TEXT throws."
  (let ((realm (make-realm)))
    (handler-case (progn (with-realm (realm) (evaluate text)) :no-throw)
      (js-condition (c)
        (with-realm (realm)
          (multiple-value-list (exception-location (js-condition-value c))))))))

(deftest api-exception-location
  ;; as Chrome's ErrorEvent: the line and column (1-based, UTF-16) of the
  ;; expression that fails (the name of a member, the bracket of an index,
  ;; the = of an assignment, the callee of a call), inside the function that
  ;; throws; a throw statement where it starts
  (is-equal '(2 8) (subseq (thrown-location (format nil "var a = 1;~%  null.x;")) 0 2))
  (is-equal '(2 5) (subseq (thrown-location (format nil "function f() {~%    throw 1;~%}~%f();")) 0 2))
  (is-equal '(2 6) (subseq (thrown-location (format nil "[1].map(v =>~% v.q.r)")) 0 2))
  (is-equal '(3 3) (subseq (thrown-location (format nil "1;~C~C2;~C~C  throw new Error('e')"
                                                    #\Return #\Newline #\Return #\Newline))
                           0 2))
  (is-equal '(3 4) (subseq (thrown-location (format nil "1;~C2;~C   throw 0"
                                                    (code-char #x2028) (code-char #x2029)))
                           0 2))
  (is-equal '(2 2 "eval") (thrown-location "1; eval('1;\\n throw 2')"))
  (is-equal '(2 3) (subseq (thrown-location (format nil "try { null.x } catch (e) {~%  throw e }")) 0 2))
  (is-equal '(1 10) (subseq (thrown-location "1 + JSON.parse('{')") 0 2))
  (is-equal '(1 12) (subseq (thrown-location "'😀'; null.x") 0 2))
  (let ((prefix "var x = {}, one = 1; f = function () {}; "))
    (flet ((at (text) (second (thrown-location (concatenate 'string prefix text)))))
      (is-equal 9 (- (at "  x.a.b = 1;") (length prefix)))       ; =
      (is-equal 7 (- (at "  x.a.b;") (length prefix)))           ; b
      (is-equal 6 (- (at "  x.a[0];") (length prefix)))          ; [
      (is-equal 10 (- (at "  x.a[0] = 1;") (length prefix)))      ; =
      (is-equal 3 (- (at "  undefinedName;") (length prefix)))   ; the name
      (is-equal 5 (- (at "  x.foo();") (length prefix)))         ; foo
      (is-equal 9 (- (at "  x[\"p\"]();") (length prefix)))     ; (
      (is-equal 3 (- (at "  one();") (length prefix)))           ; one
      (is-equal 6 (- (at "  f()();") (length prefix)))           ; the second (
      (is-equal 3 (- (at "  new one;") (length prefix)))         ; new
      (is-equal 5 (- (at "  x.p.q += 1;") (length prefix)))      ; p, as V8
      (is-equal 5 (- (at "  x.a.b++;") (length prefix)))         ; a
      (is-equal 9 (- (at "  x.a.b = f();") (length prefix)))     ; =, not the call
      (is-equal 3 (- (at "  throw new Error('t');") (length prefix))))))

(deftest api-exception-location-offset
  ;; the source of an inline script starts at a line and column of its file
  (let ((realm (make-realm)))
    (is-equal '(12 25 "page.html")
              (handler-case (progn (with-realm (realm)
                                     (evaluate "var a = 1; null.x" :name "page.html"
                                                                   :line 12 :column 9))
                                   nil)
                (js-condition (c)
                  (with-realm (realm)
                    (multiple-value-list (exception-location (js-condition-value c)))))))
    (is-equal '(13 8)
              (handler-case (progn (with-realm (realm)
                                     (evaluate (format nil "1;~%  null.x") :line 12 :column 9))
                                   nil)
                (js-condition (c)
                  (with-realm (realm)
                    (subseq (multiple-value-list
                             (exception-location (js-condition-value c)))
                            0 2)))))))

(deftest api-error-stack
  ;; as V8: a frame per active call, innermost first, at the position of
  ;; the call (or of the new that made the error)
  (let ((realm (make-realm)))
    (flet ((stack (text)
             (with-realm (realm)
               (lisp-string (evaluate text :name "s.js")))))
      (is-equal (format nil "Error: k~%    at k (s.js:1:23)~%    at s.js:2:1")
                (stack (format nil "function k() { return new Error('k') }~%k().stack")))
      (is-equal (format nil "TypeError: Cannot read properties of null (reading 'p')~%    at g (s.js:1:28)~%    at s.js:1:41")
                (stack "function g() { return null.p } try { 0; g() } catch (e) { e.stack }"))
      (is-equal (format nil "Error: a~%    at a (s.js:1:24)~%    at s.js:1:44")
                (stack "var a = () => { return new Error('a') }; a.call().stack"))
      (is-equal (format nil "Error: c~%    at new C (s.js:1:36)~%    at s.js:1:62")
                (stack "class C { constructor() { this.s = new Error('c').stack } }; new C().s"))
      (is-equal (format nil "Error: q~%    at s.js:1:1")
                (stack "Error('q').stack")))))

(deftest api-error-stack-frames
  ;; the calls of built-in functions are frames, and V8 names a method call
  ;; by the type of its receiver; Function.prototype.call adds none
  (let ((realm (make-realm)))
    (flet ((stack (text)
             (with-realm (realm)
               (lisp-string
                (evaluate (concatenate 'string "try { " text " } catch (e) { e.stack }")
                          :name "s.js")))))
      (is-equal (format nil "TypeError: Cannot read properties of null (reading 'y')~%    at s.js:1:26~%    at Array.map (<anonymous>)~%    at s.js:1:11")
                (stack "[1].map(() => null.y)"))
      (is-equal (format nil "TypeError: number 5 is not iterable (cannot read property Symbol(Symbol.iterator))~%    at new Map (<anonymous>)~%    at s.js:1:7")
                (stack "new Map(5)"))
      (is-equal (format nil "TypeError: Cannot read properties of null (reading 'y')~%    at Object.h [as g] (s.js:1:39)~%    at s.js:1:47")
                (stack "var o = {g: function h() { null.y }}; o.g()"))
      (is-equal (format nil "TypeError: Cannot read properties of null (reading 'y')~%    at A.m (s.js:1:28)~%    at s.js:1:43")
                (stack "class A { m() { null.y } }; new A().m()"))
      (is-equal (format nil "TypeError: Cannot read properties of null (reading 'y')~%    at Number.<anonymous> (s.js:1:27)~%    at s.js:1:32")
                (stack "(function () { null.y }).call(5)"))
      (is-equal (format nil "TypeError: Cannot read properties of null (reading 'y')~%    at get x (s.js:1:38)~%    at JSON.stringify (<anonymous>)~%    at s.js:1:12")
                (stack "JSON.stringify({get x() { null.y }})")))))

(deftest api-error-positions
  ;; where V8 reports an assignment to a constant and a value that is not iterable
  (let ((realm (make-realm)))
    (flet ((stack (text)
             (with-realm (realm)
               (lisp-string
                (evaluate (concatenate 'string "try { " text " } catch (e) { e.stack }")
                          :name "s.js")))))
      (is-equal (format nil "TypeError: Assignment to constant variable.~%    at s.js:1:22")
                (stack "const c = 1; c = 2"))
      (is-equal (format nil "TypeError: Assignment to constant variable.~%    at s.js:1:21")
                (stack "const c = 1; c++"))
      (is-equal (format nil "TypeError: o.x is not iterable~%    at s.js:1:35")
                (stack "var o = {}; for (var v of o.x) ;"))
      (is-equal (format nil "TypeError: 5 is not iterable~%    at s.js:1:17")
                (stack "var [a] = 5"))
      (is-equal (format nil "TypeError: Spread syntax requires ...iterable[Symbol.iterator] to be a function~%    at s.js:1:12")
                (stack "Math.max(...5)")))))

(deftest api-host-objects
  (with-fresh-realm (realm)
    (let* ((node (define-host-class realm "Node"))
           (table (make-hash-table :test 'equal))
           (element (define-host-class
                        realm "Element" :parent node
                        :get (lambda (object key)
                               (declare (ignore object))
                               (cond ((integerp key) (if (< key 3) (* key 10) :absent))
                                     (t (multiple-value-bind (v found) (gethash key table)
                                          (if found v :absent)))))
                        :set (lambda (object key value)
                               (declare (ignore object))
                               (when (and (stringp key) (> (length key) 0)
                                          (char= (char key 0) #\d))
                                 (setf (gethash key table) value)
                                 t))
                        :own-keys (lambda (object) (declare (ignore object)) (list 0 1 2))))
           (o (make-host-object element (list :my-data))))
      (define-accessor (host-class-prototype node) "nodeName"
        (lambda (this) (js-string (format nil "~A" (first (host-object-data this))))))
      (define-method (host-class-prototype node) "hello" 0
        (lambda (this args) (declare (ignore this args)) (js-string "hello")))
      (setf (property (global-object realm) "Node") (host-class-constructor node))
      (setf (property (global-object realm) "Element") (host-class-constructor element))
      (setf (property (global-object realm) "el") o)
      (is-equal "MY-DATA" (lisp-string (evaluate "el.nodeName")))
      (is-equal "hello" (lisp-string (evaluate "el.hello()")))
      (is-equal 20 (evaluate "el[2]"))
      (is (eq :undefined (evaluate "el[3]")))
      (is (eq t (evaluate "el instanceof Element && el instanceof Node")))
      (is-equal "[object Element]" (lisp-string (evaluate "Object.prototype.toString.call(el)")))
      (is-equal 7 (evaluate "el.dx = 7; el.dx"))
      (is-equal 7 (gethash "dx" table))
      (is-equal 8 (evaluate "el.other = 8; el.other"))
      (is-equal "0,1,2,other" (lisp-string (evaluate "Object.keys(el).join()")))
      (is (host-instance-p o node))
      (is-equal "TypeError" (lisp-string (evaluate "try { new Element() } catch (e) { e.name }"))))))

(deftest api-budget
  (with-fresh-realm (realm)
    (let ((old-hook (interrupt-hook)))
      (setf (interrupt-hook) (lambda () (throw-js-error :error "Script terminated")))
      (setf (step-budget) 100000)
      (is-equal "Script terminated"
                (lisp-string (evaluate "try { for (;;) {} } catch (e) { e.message }")))
      (setf (step-budget) 536870911)
      (setf (interrupt-hook) old-hook))))

(deftest api-modules
  (with-fresh-realm (realm)
    (setf (module-loader realm)
          (lambda (specifier referrer)
            (declare (ignore referrer))
            (cond ((string= specifier "./a.js")
                   (values "export let count = 1; export function inc() { count++ } export default 'A';"
                           "a.js"))
                  ((string= specifier "./b.js")
                   (values "export * from './a.js'; export const b = await Promise.resolve(5);" "b.js"))
                  (t (error "no module ~A" specifier)))))
    (multiple-value-bind (ns promise)
        (evaluate-module "import d, {count, inc} from './a.js'; import * as all from './a.js';
                          inc(); export const result = d + count + all.count;"
                         :name "main.js")
      (is (null promise))
      (is-equal "A22" (lisp-string (property ns "result"))))
    (multiple-value-bind (ns promise)
        (evaluate-module "import {b, count} from './b.js'; export const r = b + count;" :name "m2.js")
      (is (not (null promise)))
      (run-jobs)
      (is-equal 7 (property ns "r")))
    (is-equal 5 (progn (evaluate "var got; import('./b.js').then(function (ns) { got = ns.b })")
                       (run-jobs)
                       (evaluate "got")))))

;; the parsed and analyzed scripts are kept for the next run of the same
;; text (the frames of a page, the page loaded again): each realm still has
;; its own bindings, prototypes and functions
(defparameter *shared-script*
  "let count = 0;
   const proto = Object.prototype;
   class C { get kind() { return 'c'; } }
   function f() { return ++count; }
   function make() { return new C(); }
   function lazy() { return [Object.getPrototypeOf({}) === Object.prototype,
                             Object.getPrototypeOf([]) === Array.prototype,
                             Object.getPrototypeOf(make()) === C.prototype,
                             (() => { try { null.x } catch (e) { return e instanceof TypeError } })()]; }
   [f(), f(), make().kind]")

(deftest api-same-script-in-realms
  (let ((a (make-realm)) (b (make-realm)))
    (dolist (realm (list a b))
      (with-realm (realm)
        (is-equal '(1 2 "c")
                  (mapcar (lambda (v) (if (numberp v) v (lisp-string v)))
                          (js-array-to-list (evaluate *shared-script* :name "shared.js"))))))
    ;; (the functions of B are compiled first in B, those of A after)
    (with-realm (b)
      (is-equal '(t t t t) (js-array-to-list (evaluate "lazy()"))))
    (with-realm (a)
      (is-equal '(t t t t) (js-array-to-list (evaluate "lazy()")))
      (is-equal 3 (evaluate "f()")))
    (with-realm (b)
      (is-equal 3 (evaluate "f()"))
      ;; a function of A called from B uses the bindings of A
      (let ((fa (with-realm (a) (property (global-object) "f"))))
        (is-equal 4 (call-function fa :undefined))
        (is-equal 4 (evaluate "f()")))
      (is (eq t (evaluate "proto === Object.prototype"))))
    (with-realm (a)
      (is-equal 4 (evaluate "count"))))
  ;; a direct eval: its script is not shared, and works in each realm
  (dolist (realm (list (make-realm) (make-realm)))
    (with-realm (realm)
      (is-equal 3 (evaluate "var x = 1; eval('var y = 2'); x + y" :name "eval.js")))))

(deftest api-same-module-in-realms
  (flet ((load-in (realm)
           (setf (module-loader realm)
                 (lambda (specifier referrer)
                   (declare (ignore specifier referrer))
                   (values "export let count = 0; export function inc() { return ++count; }"
                           "counter.js")))
           (with-realm (realm)
             (property (evaluate-module
                        "import {count, inc} from './counter.js';
                         export function next() { return inc() + count * 10; }"
                        :name "main.js")
                       "next"))))
    (let* ((a (make-realm)) (b (make-realm))
           (next-a (load-in a)) (next-b (load-in b)))
      (with-realm (a)
        (is-equal 11 (call-function next-a :undefined))
        (is-equal 22 (call-function next-a :undefined)))
      (with-realm (b)
        (is-equal 11 (call-function next-b :undefined))))))

(deftest api-global-missing-hook
  (with-fresh-realm (realm)
    (setf (realm-hook realm :global-missing)
          (lambda (name) (if (string= name "fromHook") 42 :absent)))
    (is-equal 42 (evaluate "fromHook"))
    (is-equal "undefined" (lisp-string (evaluate "typeof __nothing__")))
    (is-equal "ReferenceError"
              (lisp-string (evaluate "try { __nothing__ } catch (e) { e.name }")))))
