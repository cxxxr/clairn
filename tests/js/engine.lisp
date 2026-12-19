;;;; Tests of the engine as a whole: scripts and their results.

(defpackage :clairn-tests/js/engine
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/unicode #:js)
  (:import-from :clairn/js/builtins-global)
  (:import-from :clairn/js/eval)
  (:import-from :clairn/js/compile-core #:*hot-call-threshold*)
  (:import-from :clairn/js/promise)
  (:import-from :clairn/js/realm)
  (:import-from :clairn/js/unicode)
  (:export #:*test-realm*))

(in-package :clairn-tests/js/engine)

(defvar *test-realm* nil)

(defun js (text)
  "The value of the script TEXT, shown as a Lisp string."
  (let ((realm (or *test-realm* (setf *test-realm* (clairn/js/realm::make-realm)))))
    (handler-case
        (clairn/js/realm::with-realm (realm)
          (let ((v (clairn/js/eval::run-script (clairn/js/unicode::lisp-string-to-utf16 text))))
            (clairn/js/promise::run-microtasks)
            (clairn/js/builtins-global::inspect-value v 1)))
      (clairn/js/realm::js-condition (c)
        (format nil "THROW ~A" (clairn/js/realm::js-condition-message c))))))

(deftest engine-basics
  (is-equal "3" (js "1+2"))
  (is-equal "25" (js "var x = 10; x * 2.5"))
  (is-equal "7" (js "function f(a,b){return a+b} f(3,4)"))
  (is-equal "499500" (js "let s = 0; for (let i = 0; i < 1000; i++) s += i; s"))
  (is-equal "3" (js "var o = {a:1, b:{c:[1,2,3]}}; o.b.c[1] + o.a"))
  (is-equal "'boom true'"
            (js "(function(){ try { throw new TypeError('boom') } catch (e) { return e.message + ' ' + (e instanceof Error) } })()"))
  (is-equal "'a2bx'" (js "`a${1+1}b${'x'}`"))
  (is-equal "'undefined object 0.30000000000000004'"
            (js "typeof undefinedVar + ' ' + typeof null + ' ' + (0.1+0.2)"))
  (is-equal "6765" (js "var fib = function(n){ return n < 2 ? n : fib(n-1) + fib(n-2) }; fib(20)"))
  (is-equal "'2,0'"
            (js "label: for (var i = 0; i < 3; i++) { for (var j = 0; j < 3; j++) { if (j == 1) continue label; if (i == 2) break label; } } i + ',' + j"))
  (is-equal "5" (js "(function(){ return arguments.length + arguments[1] })(1, 2, 3)"))
  (is-equal "THROW ReferenceError: nope is not defined" (js "nope.x")))

(deftest engine-classes
  (is-equal "20"
            (js "class A { constructor(x){this.x=x} get y(){return this.x*2} static s(){return 7} } class B extends A { #p = 5; constructor(){ super(4) } m(){ return this.y + this.#p + B.s() } } new B().m()"))
  (is-equal "true" (js "var o2 = {m(){ return super.toString === Object.prototype.toString }}; o2.m()")))

(deftest engine-generators
  (is-equal "[ 1, 42, 99, true ]"
            (js "function* g(){ let x = yield 1; try { yield x * 2 } finally { yield 99 } } var it = g(); [it.next().value, it.next(21).value, it.return(5).value, it.next().done]")))

(deftest engine-destructuring
  (is-equal "[ 1, 3, 4, { e: 5, f: 6 } ]"
            (js "var {a, b: [c, d = 4], ...rest} = {a: 1, b: [3], e: 5, f: 6}; [a, c, d, rest]")))

(deftest engine-eval
  (is-equal "6" (js "eval('var q = 5; q + 1')"))
  (is-equal "3" (js "(function(){ eval('var zz = 3'); return zz })()")))

(deftest engine-stack-overflow
  (is-equal "'RangeError: Maximum call stack size exceeded'"
            (js "function deep(n){ return deep(n+1) } try { deep(0) } catch (e) { e.constructor.name + ': ' + e.message }")))

(deftest engine-deep-recursion-through-natives
  ;; closures, native callbacks, try/finally, getters and spreads between the frames
  (is-equal "true"
            (js "function f1(n) { try { return [n].map(function (x) { return g1(x) })[0] } finally { } }
                 var o1 = { get v() { return f1(this.n) } };
                 function g1(n) { var p = Object.create(o1); p.n = n + 1; return 1 + Math.max(...[p.v]) }
                 var r1; try { f1(0) } catch (e) { r1 = e instanceof RangeError } r1"))
  (is-equal "true"
            (js "var deep = []; for (var i = 0, a = deep; i < 100000; i++) { a[0] = []; a = a[0] }
                 var r2; try { JSON.stringify(deep); r2 = 'no error' } catch (e) { r2 = e instanceof RangeError || e instanceof TypeError } r2"))
  (is-equal "'ok'" (js "var chain1 = '1'; for (var ci = 0; ci < 20000; ci++) chain1 += '+1'; eval(chain1) === 20001 ? 'ok' : 'bad'")))

(deftest engine-long-operator-chains
  (is-equal "'ok'" (js "var chain2 = 'false'; for (var cj = 0; cj < 20000; cj++) chain2 += '||false'; eval(chain2 + '||7') === 7 ? 'ok' : 'bad'"))
  (is-equal "20000" (js "var chain3 = '\\'\\''; for (var ck = 0; ck < 20000; ck++) chain3 += '+\\'x\\''; eval(chain3).length")))

(deftest function-parameter-slots
  (is-equal "'1,2,3,4,5|1,2,,,|42|undefined'"
            (js "(() => {
              function args(a,b,c,d,e){ return [a,b,c,d,e].join() }
              function local(a){ var x; return typeof x }
              const capture = (a,b,c,d) => () => a+b+c+d;
              const f = capture(10,10,10,12);
              capture(1,2,3,4);
              return [args(1,2,3,4,5), args(1,2), f(), local(3)].join('|')
            })()")))

(deftest local-method-compilation
  (let ((*hot-call-threshold* 0))
    (is-equal "'get,arg,call,12'"
              (js "(function(){
                     var trace=[], o={n:5,get f(){trace.push('get');
                       return function(a,b){trace.push('call');return this.n+a+b}}};
                     function invoke(o,g){return o.f(g(),o=4)}
                     var n=invoke(o,()=>{trace.push('arg');return 3});
                     return trace.concat(n).join()
                   })()"))
    (is-equal "'1,2,3,4'"
              (js "(function(f){return f(1,2,3,4)})((...a)=>a.join())"))
    (is-equal "'1,0'" (js "(function(){function empty(){return []}
                            var a=empty();a.push(1);return [a.length,empty().length].join()})()"))))

(deftest local-function-compilation
  (let ((*hot-call-threshold* 0))
    (is-equal "7" (js "(function(n,x){var s=1; while(n>0){s=s+x;n--}return s})(3,2)"))
    (is-equal "'122'" (js "(function(n,x){var s=1; while(n>0){s=s+x;n--}return s})(2,'2')"))
    (is-equal "-Infinity" (js "1/(function(n,x){while(n>0){x=x*2;n--}return x})(2,-0)"))
    (is-equal "true" (js "(function(a,b){return a===null || b===void 0})(1)"))
    (is-equal "12" (js "(function(n){var s=0;for(var i=0;i<n;i++)s=s+i*2;return s})(4)"))
    (is-equal "9" (js "(function(){function get(o,k){return o[k]}
                         return get({get a(){return get({a:9},'a')}},'a')})()"))
    (is-equal "3" (js "(function(){function get(o,k){return o[k]}
                         try{get(null,'a')}catch(e){return get({a:3},'a')}})()"))
    (is-equal "5" (js "(function(x){return function(y){return x+y}})(2)(3)"))
    (is-equal "2" (js "(function(x){switch(typeof x){case 'number':return 2;default:return 0}})(4)"))))
