;;;; Tests of the built-ins: promise.
;;;;
;;;; Each script ends in a string; the expected values were recorded from
;;;; Node.js (V8) and checked against the specification.  The scripts of
;;;; one test share the global object, and the microtasks run after each.

(defpackage :clairn-tests/js/builtins-promise
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn-tests/js/unicode #:js)
  (:import-from :clairn/js/eval)
  (:import-from :clairn/js/promise)
  (:import-from :clairn/js/realm)
  (:import-from :clairn/js/types)
  (:import-from :clairn/js/unicode))

(in-package :clairn-tests/js/builtins-promise)

(deftest promise-basics
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'function1Promise[object Promise]true21111110true'"
            (js "''+typeof Promise+Promise.length+Promise.name+Object.prototype.toString.call(Promise.resolve())+(Promise[Symbol.species]===Promise)+Promise.prototype.then.length+Promise.prototype.catch.length+Promise.prototype.finally.length+Promise.all.length+Promise.race.length+Promise.resolve.length+Promise.reject.length+Promise.withResolvers.length+(Promise.prototype.constructor===Promise)"))
  (is-equal "'TypeError TypeError TypeError TypeError TypeError TypeError TypeError'"
            (js "E(function(){return Promise(function(){})})+' '+E(function(){return new Promise(1)})+' '+E(function(){return new Promise()})+' '+E(function(){return Promise.prototype.then.call({},1)})+' '+E(function(){return Promise.resolve.call(1,1)})+' '+E(function(){return Promise.reject.call({},1)})+' '+E(function(){return Promise.all.call(undefined,[])})"))
  (is-equal "'truetruetruetruetrue'"
            (js "(function(){var p=Promise.resolve(1);var q=new Promise(function(r){r(1)});return ''+(Promise.resolve(p)===p)+(Promise.resolve(q)===q)+(p.then()!==p)+(p instanceof Promise)+(p.then() instanceof Promise)})()"))
  (is-equal "'x'"
            (js "globalThis.pl1='';function L1(x){pl1+=x+' '};L1('start');Promise.resolve(1).then(function(v){L1('a'+v);return Promise.resolve(2)}).then(function(v){L1('b'+v)}).finally(function(){L1('fin')});new Promise(function(res,rej){L1('ex');rej(new Error('boom'))}).catch(function(e){L1('c:'+e.message)});queueMicrotask(function(){L1('qm')});Promise.reject(7).then(null,function(e){L1('r'+e);throw 8}).then(function(){L1('no')},function(e){L1('r'+e)});L1('end');'x'"))
  (is-equal "'start ex end a1 c:boom qm r7 r8 b2 fin '"
            (js "pl1"))
  (is-equal "'x'"
            (js "globalThis.pl2='';function L2(x){pl2+=x+' '};var res2;var p2=new Promise(function(r){res2=r});p2.then(function(v){L2('1:'+v)});p2.then(function(v){L2('2:'+v)});res2('v');res2('w');p2.then(function(v){L2('3:'+v)});var thenable={then:function(f,r){L2('then-called');f('T')}};Promise.resolve(thenable).then(function(v){L2('th:'+v)});new Promise(function(r){r(thenable);L2('after-r')}).then(function(v){L2('th2:'+v)});var self=new Promise(function(r){setSelf=r});var setSelf;'x'"))
  (is-equal "'after-r 1:v 2:v 3:v then-called then-called th:T th2:T '"
            (js "pl2"))
  (is-equal "'x'"
            (js "globalThis.pl3='';function L3(x){pl3+=x+' '};var cyc;var pc=new Promise(function(r){cyc=r});cyc(pc);pc.catch(function(e){L3(e.constructor.name)});new Promise(function(r,j){r(1);j(2);throw 3}).then(function(v){L3('once'+v)},function(e){L3('bad'+e)});new Promise(function(r,j){throw 4}).catch(function(e){L3('thrown'+e)});Promise.resolve({get then(){throw 5}}).catch(function(e){L3('getter'+e)});Promise.resolve(1).then(2,3).then(function(v){L3('pass'+v)});Promise.reject(1).then(2,3).catch(function(v){L3('rpass'+v)});'x'"))
  (is-equal "'TypeError once1 thrown4 getter5 pass1 rpass1 '"
            (js "pl3")))

(deftest promise-ordering
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'x'"
            (js "globalThis.po1='';function O1(x){po1+=x+' '};var a=Promise.resolve();a.then(function(){O1(1);return Promise.resolve()}).then(function(){O1('after-inner')});a.then(function(){O1(2)}).then(function(){O1(3)}).then(function(){O1(4)}).then(function(){O1(5)}).then(function(){O1(6)});(async function(){O1('as1');await null;O1('as2');await a;O1('as3');await {then(f){f()}};O1('as4')})();'x'"))
  (is-equal "'as1 1 2 as2 3 as3 4 after-inner 5 as4 6 '"
            (js "po1"))
  (is-equal "'x'"
            (js "globalThis.po2='';function O2(x){po2+=x+' '};Promise.resolve().finally(function(){O2('f1')}).then(function(){O2('f1t')});Promise.reject(1).finally(function(){O2('f2');return 99}).catch(function(e){O2('f2c'+e)});Promise.resolve(5).finally(function(){throw 6}).catch(function(e){O2('f3c'+e)});Promise.resolve(5).finally(function(){return Promise.reject(7)}).catch(function(e){O2('f4c'+e)});Promise.resolve(8).finally().then(function(v){O2('f5'+v)});Promise.resolve().then(function(){O2('t1')}).then(function(){O2('t2')}).then(function(){O2('t3')}).then(function(){O2('t4')}).then(function(){O2('t5')});'x'"))
  (is-equal "'f1 f2 t1 f3c6 f58 t2 t3 f1t f2c1 f4c7 t4 t5 '"
            (js "po2"))
  (is-equal "'x'"
            (js "globalThis.po3='';function O3(x){po3+=x+' '};class SP extends Promise{constructor(e){O3('ctor');super(e)}static get [Symbol.species](){O3('species');return Promise}};var sp=SP.resolve(1);var d=sp.then(function(v){O3('v'+v)});O3(''+(sp instanceof SP)+(d instanceof SP)+(d instanceof Promise));class SQ extends Promise{};var sq=new SQ(function(r){r(2)});var d2=sq.then(function(v){O3('q'+v);return 3});O3(''+(d2 instanceof SQ));d2.finally(function(){O3('qf')}).then(function(v){O3('qv'+v+(SQ.reject(1).catch(function(){}) instanceof SQ))});'x'"))
  (is-equal "'ctor species truefalsetrue true v1 q2 qf qv3true '"
            (js "po3")))

(deftest promise-combinators
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'x'"
            (js "globalThis.pc1='';function C1(x){pc1+=x+' '};Promise.all([1,Promise.resolve(2),new Promise(function(r){r(3)}),{then(f){f(4)}}]).then(function(v){C1('all:'+J(v))});Promise.all([]).then(function(v){C1('all0:'+v.length)});Promise.all([1,Promise.reject('x'),Promise.reject('y')]).catch(function(e){C1('allrej:'+e)});Promise.allSettled([1,Promise.reject(2)]).then(function(v){C1('as:'+v[0].status+v[0].value+v[1].status+v[1].reason+J(Object.keys(v[0]))+J(Object.keys(v[1])))});Promise.any([Promise.reject(1),Promise.reject(2)]).catch(function(e){C1('any:'+e.constructor.name+J(e.errors)+(e instanceof Error)+Object.getOwnPropertyDescriptor(e,'errors').enumerable)});Promise.any([Promise.reject(1),5,6]).then(function(v){C1('any:'+v)});Promise.any([]).catch(function(e){C1('any0:'+e.errors.length)});Promise.race([new Promise(function(){}),5,6]).then(function(v){C1('race'+v)});Promise.race([Promise.reject(1),5]).catch(function(v){C1('racerej'+v)});Promise.all(5).catch(function(e){C1('notiter:'+e.constructor.name)});Promise.all('ab').then(function(v){C1('str:'+J(v))});'x'"))
  (is-equal "'all0:0 any0:0 notiter:TypeError allrej:x as:fulfilled1rejected2status,valuestatus,reason any:AggregateError1,2truefalse any:5 race5 racerej1 str:a,b all:1,2,3,4 '"
            (js "pc1"))
  (is-equal "'x'"
            (js "globalThis.pc2='';function C2(x){pc2+=x+' '};var closed2=0;function mkIter(n,bad){return {[Symbol.iterator](){var i=0;return {next(){if(bad&&i==1)throw 'iter-err';return i<n?{value:i++,done:false}:{done:true}},return(){closed2++;return {}}}}}}var origResolve=Promise.resolve;Promise.resolve=function(v){if(v==1)throw 'res-err';return origResolve.call(this,v)};Promise.all(mkIter(3)).catch(function(e){C2('a:'+e+closed2)});Promise.resolve=origResolve;Promise.all(mkIter(3,true)).catch(function(e){C2('b:'+e+closed2)});Promise.race(mkIter(2)).then(function(v){C2('c:'+v+closed2)});var cnt=0;var saved=Promise.resolve;Object.defineProperty(Promise,'resolve',{get(){cnt++;return saved},configurable:true});Promise.all([1,2,3]).then(function(v){C2('d:'+cnt)});Object.defineProperty(Promise,'resolve',{value:saved,writable:true,configurable:true});'x'"))
  (is-equal "'a:res-err1 b:iter-err1 c:01 d:1 '"
            (js "pc2"))
  (is-equal "'x'"
            (js "globalThis.pc3='';function C3(x){pc3+=x+' '};var wr=Promise.withResolvers();wr.promise.then(function(v){C3('wr'+v)});wr.resolve(1);wr.reject(2);C3(J(Object.keys(wr))+typeof wr.resolve+wr.resolve.length+wr.resolve.name.length);Promise.try(function(a,b){return a+b},1,2).then(function(v){C3('try'+v)});Promise.try(function(){throw 9}).catch(function(e){C3('tryc'+e)});var fns=[];function Cap(ex){var self=this;ex(function(v){self.v=v;C3('capres:'+J(v))},function(e){C3('caprej:'+e)})}Cap.resolve=function(v){return {then:function(f,r){fns[fns.length]=f}}};Promise.all.call(Cap,[1,2]);fns[0]('A');fns[0]('again');fns[1]('B');C3(''+fns[0].length+fns[0].name.length);'x'"))
  (is-equal "'promise,resolve,rejectfunction10 capres:A,B 10 wr1 try3 tryc9 '"
            (js "pc3")))

;;; The embedder's hook for unhandled rejections (HostPromiseRejectionTracker).
(deftest promise-rejection-tracking
  (let ((realm (clairn/js/realm::make-realm))
        (events '()))
    (setf (getf (clairn/js/types::realm-hooks realm) :promise-rejection)
          (lambda (promise operation)
            (declare (ignore promise))
            (push operation events)))
    (flet ((run (text)
             (clairn/js/realm::with-realm (realm)
               (clairn/js/eval::run-script (clairn/js/unicode::lisp-string-to-utf16 text))
               (clairn/js/promise::run-microtasks))
             (prog1 (reverse events) (setf events '()))))
      ;; two unhandled rejections; one handled at once; one promise derived
      ;; by then() that is rejected by its handler
      (is-equal '(:reject :reject :reject :handle :reject)
                (run "var p = Promise.reject(1); var q = new Promise(function (_, r) { r(2) }); Promise.reject(3).catch(function () {}); var h = Promise.resolve().then(function () { throw 4 });"))
      ;; handling later; finally() handles q; the promise that rethrows the
      ;; reason is rejected, then adopted (handled) by the result of
      ;; finally(), which is rejected in turn
      (is-equal '(:handle :handle :reject :handle :reject)
                (run "p.then(null, function () {}); q.finally(function () {});"))
      ;; a handled promise is not reported again; await handles
      (is-equal '(:handle)
                (run "p.catch(function () {}); (async function () { try { await h } catch (e) {} })();"))
      ;; the combinators handle their elements; the result already has a handler
      (is-equal '(:reject :handle)
                (run "Promise.all([Promise.reject(5)]).catch(function () {});")))))
