;;;; Tests of the built-ins: reflect.
;;;;
;;;; Each script ends in a string; the expected values were recorded from
;;;; Node.js (V8) and checked against the specification.  The scripts of
;;;; one test share the global object, and the microtasks run after each.

(defpackage :clairn-tests/js/builtins-reflect
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-reflect)

(deftest reflect-functions
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'1truefalsetrue2truefalse1,3,z,a,symtrue3false3undefined'"
            (js "(function(){var o={a:1};var r=''+Reflect.get(o,'a')+Reflect.has(o,'a')+Reflect.has(o,'b')+Reflect.set(o,'b',2)+o.b+Reflect.deleteProperty(o,'a')+('a' in o)+J(Reflect.ownKeys({z:1,3:1,1:1,[Symbol.iterator]:1,a:1}))+Reflect.defineProperty(o,'c',{value:3})+o.c+Reflect.defineProperty(o,'c',{value:4})+Reflect.getOwnPropertyDescriptor(o,'c').value+Reflect.getOwnPropertyDescriptor(o,'zz');return r})()"))
  (is-equal "'truetrue1truetruefalsefalsetruefalsefalse'"
            (js "(function(){var o={};var p={q:1};return ''+(Reflect.getPrototypeOf(o)===Object.prototype)+Reflect.setPrototypeOf(o,p)+o.q+Reflect.isExtensible(o)+Reflect.preventExtensions(o)+Reflect.isExtensible(o)+Reflect.setPrototypeOf(o,{})+Reflect.setPrototypeOf(o,p)+Reflect.set(o,'n',1)+Reflect.defineProperty(o,'n',{value:1})})()"))
  (is-equal "'673true7truetrue'"
            (js "(function(){function F(a,b){this.s=a+b;this.nt=new.target}function G(){}var x=Reflect.construct(F,[1,2]);var y=Reflect.construct(F,[3,4],G);return ''+Reflect.apply(function(a,b){return this.k+a+b},{k:1},[2,3])+Reflect.apply(function(a,b){return a>b?a:b},null,{length:2,0:5,1:7})+x.s+(x instanceof F)+y.s+(y instanceof G)+(Object.getPrototypeOf(y)===G.prototype)})()"))
  (is-equal "'true5falsefalsefalsefalsefalse'"
            (js "(function(){var recv={};var o={get g(){return this},set s(v){this.got=v}};Reflect.set(o,'s',5,recv);var frozen=Object.freeze({x:1});return ''+(Reflect.get(o,'g',recv)===recv)+recv.got+Reflect.set(frozen,'x',2)+Reflect.set(frozen,'y',2)+Reflect.deleteProperty(frozen,'x')+Reflect.set({},'a',1,5)+Reflect.set({},'a',1,frozen)})()"))
  (is-equal "'TypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeError[object Reflect]3223'"
            (js "E(function(){return Reflect.get(1,'a')})+E(function(){return Reflect.apply(1)})+E(function(){return Reflect.construct(function(){},[],1)})+E(function(){return Reflect.construct(()=>{},[])})+E(function(){return Reflect.setPrototypeOf({},1)})+E(function(){return Reflect.ownKeys('a')})+E(function(){return Reflect.defineProperty({},'a',1)})+E(function(){return new Reflect()})+E(function(){return Reflect.apply(function(){},null,1)})+Object.prototype.toString.call(Reflect)+Reflect.apply.length+Reflect.construct.length+Reflect.get.length+Reflect.set.length")))

(deftest proxy-traps
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'get,set,getOwnPropertyDescriptor,defineProperty,has,deleteProperty,defineProperty,getOwnPropertyDescriptor,ownKeys,getOwnPropertyDescriptor,getOwnPropertyDescriptor,getPrototypeOf,setPrototypeOf,isExtensible,preventExtensions,getPrototypeOf,2'"
            (js "(function(){var log='';var t={a:1};var h={};var names=['get','set','has','deleteProperty','defineProperty','getOwnPropertyDescriptor','ownKeys','getPrototypeOf','setPrototypeOf','isExtensible','preventExtensions'];for(var n of names)(function(n){h[n]=function(){log+=n+',';return Reflect[n].apply(null,arguments)}})(n);var p=new Proxy(t,h);p.a;p.b=2;'a' in p;delete p.a;Object.defineProperty(p,'c',{value:1,configurable:true});Object.getOwnPropertyDescriptor(p,'c');Object.keys(p);Object.getPrototypeOf(p);Object.setPrototypeOf(p,null);Object.isExtensible(p);Object.preventExtensions(p);p instanceof Object;return log+t.b})()"))
  (is-equal "'1d:bd:1truefalsea,qobjectd:zzzd:sym'"
            (js "(function(){var p=new Proxy({a:1},{get(t,k,r){return k in t?t[k]:'d:'+(typeof k==='symbol'?'sym':k)},has(t,k){return k=='zz'||k in t},ownKeys(t){return ['a','q']},getOwnPropertyDescriptor(t,k){return {value:1,enumerable:true,configurable:true}}});return ''+p.a+p.b+p[1]+('zz' in p)+('yy' in p)+J(Object.keys(p))+typeof p+Object.create(p).zzz+p[Symbol.iterator]})()"))
  (is-equal "'313truefunctionobject5true1TypeErrorTypeErrorTypeError15020200'"
            (js "(function(){var fp=new Proxy(function(a,b){return a+b},{apply(t,th,args){return t.apply(th,args)*10+(th===undefined?1:0)},construct(t,args,nt){return {made:args.length,nt:nt===fp}}});var plain=new Proxy(function(a){this.a=a},{});var obj=new Proxy({},{});var arrow=new Proxy(()=>1,{});var n=new fp(1,2,3);return ''+fp(1,2)+n.made+n.nt+typeof fp+typeof obj+new plain(5).a+(new plain(1) instanceof plain)+plain.length+plain.name+E(function(){return obj()})+E(function(){return new obj})+E(function(){return new arrow})+arrow()+fp.call(null,2,3)+fp.bind(null,1)(1)+Reflect.apply(fp,null,[1,1])+Reflect.construct(fp,[]).made})()"))
  (is-equal "'1TypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorfunctionobjectTypeErrorproxy,revoke0TypeErrorTypeErrorTypeError2false'"
            (js "(function(){var r=Proxy.revocable({a:1},{});var p=r.proxy;var before=p.a;var rf=Proxy.revocable(function(){},{});r.revoke();r.revoke();rf.revoke();return ''+before+E(function(){return p.a})+E(function(){p.a=1})+E(function(){return 'a' in p})+E(function(){return Object.keys(p)})+E(function(){return Object.getPrototypeOf(p)})+E(function(){return rf.proxy()})+typeof rf.proxy+typeof p+E(function(){return new Proxy(p,{})})+J(Object.keys(r))+r.revoke.length+E(function(){return Proxy({}, {})})+E(function(){return new Proxy(1,{})})+E(function(){return new Proxy({},1)})+Proxy.length+('prototype' in Proxy)})()"))
  (is-equal "'41,2,3,41,2 @,length,0,length,1,length,a,b[object Array][object Object][object Function]'"
            (js "(function(){var arr=new Proxy([1,2,3],{});var log='';var parr=new Proxy([1,2],{get(t,k,r){log+=(typeof k==='symbol'?'@':k)+',';return Reflect.get(t,k,r)}});var sp=J([...parr]);arr[3]=4;var o=new Proxy({a:1,b:{c:2}},{});var copy={...o};return ''+arr.length+J(arr)+sp+' '+log+J(Object.keys(copy))+Object.prototype.toString.call(arr)+Object.prototype.toString.call(o)+Object.prototype.toString.call(new Proxy(function(){},{}))})()"))
  (is-equal "'1026truefalsefalseTypeErrorTypeError'"
            (js "(function(){var t={};var p=new Proxy(t,{set(tt,k,v,r){tt[k]=v*2;return true},deleteProperty(tt,k){return false},defineProperty(tt,k,d){d.value+=1;return Reflect.defineProperty(tt,k,d)}});p.x=5;Object.defineProperty(p,'y',{value:1,configurable:true,writable:true});var child=Object.create(p);child.z=3;return ''+t.x+t.y+t.z+('z' in child)+child.hasOwnProperty('z')+(delete p.x)+E(function(){'use strict';delete p.x})+E(function(){'use strict';var q=new Proxy({},{set(){return false}});q.a=1})})()"))
  (is-equal "'true17mtrapfalseTypeErrorfalse'"
            (js "(function(){class Base{constructor(){return new Proxy(this,{get(t,k){return 'trap'},has(){return false},defineProperty(){throw 1},getOwnPropertyDescriptor(){throw 2},ownKeys(){throw 3}})}}class A extends Base{#x=1;#m(){return 'm'}static has(o){return #x in o}static get(o){return o.#x}static set(o,v){o.#x=v;return o.#x}static m(o){return o.#m()}}var a=new A(),b=new A();A.set(b,7);return ''+A.has(a)+A.get(a)+A.get(b)+A.m(a)+a.foo+A.has(new Proxy({},{}))+E(function(){return A.get(new Proxy({},{}))})+A.has({})})()")))

(deftest proxy-invariants
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'TypeErrorTypeError2TypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorfine'"
            (js "(function(){var t={};Object.defineProperty(t,'nc',{value:1});Object.defineProperty(t,'acc',{get:undefined,set:undefined});var p=new Proxy(t,{get(){return 2},set(){return true},has(){return false},deleteProperty(){return true},getOwnPropertyDescriptor(){return undefined},defineProperty(){return true},ownKeys(){return []}});return E(function(){return p.nc})+E(function(){return p.acc})+E(function(){return p.other})+E(function(){'use strict';p.nc=5})+E(function(){p.acc=1})+E(function(){return 'nc' in p})+E(function(){return delete p.nc})+E(function(){return Object.getOwnPropertyDescriptor(p,'nc')})+E(function(){return Object.keys(p)})+E(function(){Object.defineProperty(p,'zz',{value:1,configurable:false})})+E(function(){Object.defineProperty(p,'ok',{value:1,configurable:true});return 'fine'})})()"))
  (is-equal "'TypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeError|TypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeError'"
            (js "(function(){var t=Object.preventExtensions({a:1});var p=new Proxy(t,{has(){return false},getPrototypeOf(){return Function.prototype},setPrototypeOf(){return true},isExtensible(){return true},ownKeys(){return ['a','b']},getOwnPropertyDescriptor(){return undefined},defineProperty(){return true},deleteProperty(){return true}});var p2=new Proxy({},{preventExtensions(){return true},isExtensible(){return false},getPrototypeOf(){return 1},ownKeys(){return ['a','a']},getOwnPropertyDescriptor(){return 1}});var p3=new Proxy({},{ownKeys(){return [1]},getOwnPropertyDescriptor(t,k){return {value:1,configurable:false}}});return E(function(){return 'a' in p})+E(function(){return Object.getPrototypeOf(p)})+E(function(){return Object.setPrototypeOf(p,{})})+E(function(){return Object.isExtensible(p)})+E(function(){return Reflect.ownKeys(p)})+E(function(){return Object.getOwnPropertyDescriptor(p,'a')})+E(function(){return Object.defineProperty(p,'n',{value:1})})+E(function(){return delete p.a})+'|'+E(function(){return Object.preventExtensions(p2)})+E(function(){return Object.isExtensible(p2)})+E(function(){return Object.getPrototypeOf(p2)})+E(function(){return Reflect.ownKeys(p2)})+E(function(){return Object.getOwnPropertyDescriptor(p2,'a')})+E(function(){return Reflect.ownKeys(p3)})+E(function(){return Object.getOwnPropertyDescriptor(p3,'a')})})()"))
  (is-equal "'TypeErrorundefinedfalsemetameta11'"
            (js "(function(){var p=new Proxy({},{get:1});var p2=new Proxy({},{get:null,has:undefined});var hp=new Proxy({},{get(t,k){return k==='get'?function(){return 'meta'}:undefined}});var p3=new Proxy({a:1},hp);var deep={};var d=deep;for(var i=0;i<50;i++)d=new Proxy(d,{});d.x=1;return E(function(){return p.a})+p2.a+('a' in p2)+p3.a+p3.zz+d.x+deep.x})()")))

(deftest iterator-helpers
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'2,5,8,11|2,4|1,2|4|1,10,2,20,3,30,4,40|10116|1,2,3,4truefalse3undefined|4|1,2,3,41,2,3,4'"
            (js "(function(){function* g(){yield 1;yield 2;yield 3;yield 4}return J(g().map(function(x,i){return x*2+i}))+'|'+J(g().filter(function(x,i){return x%2==0}))+'|'+J(g().take(2))+'|'+J(g().drop(3))+'|'+J(g().flatMap(function(x){return [x,x*10]}))+'|'+g().reduce(function(a,b){return a+b})+g().reduce(function(a,b,i){return a+b+i},100)+'|'+J(g().toArray())+g().some(function(x){return x==3})+g().every(function(x){return x<3})+g().find(function(x){return x>2})+g().find(function(x){return x>9})+'|'+J(g().map(function(x){return x+1}).filter(function(x){return x>2}).take(2).drop(1))+'|'+J(g().take(0))+J(g().drop(0))+J(g().take(Infinity))+J(g().drop(Infinity))})()"))
  (is-equal "'1:0,2:1,functionIterator0[object Iterator Helper]truetrueIteratortruetruetrueTypeErrorTypeErrortrue'"
            (js "(function(){var out='';function* g(){yield 1;yield 2}g().forEach(function(v,i){out+=v+':'+i+','});var h=g().map(function(x){return x});return out+typeof Iterator+Iterator.name+Iterator.length+Object.prototype.toString.call(h)+(Object.getPrototypeOf(Object.getPrototypeOf(h))===Iterator.prototype)+(h[Symbol.iterator]()===h)+Iterator.prototype[Symbol.toStringTag]+(Iterator.prototype.constructor===Iterator)+(g() instanceof Iterator)+([].values() instanceof Iterator)+E(function(){return new Iterator})+E(function(){return Iterator()})+(new (class extends Iterator{}) instanceof Iterator)})()"))
  (is-equal "'0,11trueundefined2true3trueRangeError4true536false7'"
            (js "(function(){var closed=0;function mk(){var i=0;return {__proto__:Iterator.prototype,next(){return {value:i++,done:false}},return(){closed++;return {}}}}var t=mk().take(2);var r=J(t)+closed;var m=mk().map(function(x){return x});m.next();var rr=m.return();r+=''+rr.done+rr.value+closed+m.next().done;var m2=mk().map(function(x){return x});m2.return();r+=''+closed+m2.next().done;r+=E(function(){return mk().map(function(x){throw new RangeError()}).next()})+closed;r+=mk().some(function(x){return x==2})+''+closed+mk().find(function(x){return x==3})+closed+mk().every(function(x){return x<1})+closed;return r})()"))
  (is-equal "'inner-closed,outer-closed,TypeErrorTypeError|inner-closed,outer-closed,outer-closed,outer-closed,'"
            (js "(function(){var log='';var inner={[Symbol.iterator](){var i=0;return {next(){return {value:i++,done:i>3}},return(){log+='inner-closed,';return {}}}}};var outer={__proto__:Iterator.prototype,next(){return {value:1,done:false}},return(){log+='outer-closed,';return {}}};var fm=outer.flatMap(function(){return inner});fm.next();fm.next();fm.return();var r=log+E(function(){return outer.flatMap(function(){return 'str'}).next()})+E(function(){return outer.flatMap(function(){return 5}).next()});return r+'|'+log})()"))
  (is-equal "'truetrue1truetruea,b10,12TypeErrorTypeError1,1function'"
            (js "(function(){var w=Iterator.from({next(){return {value:1,done:false}}});var g=(function*(){yield 1})();var s=Iterator.from('ab');var a=Iterator.from([5,6]);return ''+(Object.getPrototypeOf(w)!==Iterator.prototype)+(w instanceof Iterator)+w.next().value+w.return().done+(Iterator.from(g)===g)+J(s)+J(a.map(function(x){return x*2}))+E(function(){return Iterator.from(5)})+E(function(){return Iterator.from(null)})+J(w.take(2))+typeof w.map})()"))
  (is-equal "'TypeErrorRangeErrorRangeErrorRangeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeError5true[object T]'"
            (js "(function(){function* g(){yield 1}var it=g();return E(function(){return it.map(1)})+E(function(){return it.take(-1)})+E(function(){return it.take(NaN)})+E(function(){return it.drop()})+E(function(){return it.reduce(1)})+E(function(){return (function*(){})().reduce(function(){})})+E(function(){return Iterator.prototype.map.call(1,function(){})})+E(function(){return Iterator.prototype.toArray.call({next:1})})+E(function(){var h=g().map(function(){return h.next()});return h.next()})+E(function(){var o={};Iterator.prototype.constructor=1;return 'no'})+(function(){var o={__proto__:Iterator.prototype};o.constructor=5;o[Symbol.toStringTag]='T';return ''+o.constructor+o.hasOwnProperty('constructor')+Object.prototype.toString.call(o)})()})()")))

;;; Later than what the recorded Node.js has.
(deftest iterator-helpers-recent
  (is-equal "'1,2,a,b,3|true|TypeError|TypeError|done'"
            (js "(function(){function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+x}return s}function E(f){try{return ''+f()}catch(e){return e.constructor.name}}function* g(){yield 3}var c=Iterator.concat([1,2],'ab'.split(''),g());var closed=false;var it=Iterator.concat({[Symbol.iterator](){return {next(){return {value:1,done:false}},return(){closed=true;return {}}}}});it.next();it.return();return J(c)+'|'+closed+'|'+E(function(){return Iterator.concat(1)})+'|'+E(function(){return Iterator.concat({})})+'|'+(Iterator.concat().next().done?'done':'')})()"))
  ;; an invalid argument closes the receiver; limits above 2^53 - 1 are errors
  (is-equal "'TypeError1RangeError2RangeError3RangeError3ok'"
            (js "(function(){function E(f){try{return ''+f()}catch(e){return e.constructor.name}}var closed=0;var it={__proto__:Iterator.prototype,get next(){throw new Error('next is not read')},return(){closed++;return {}}};return E(function(){return it.map(1)})+closed+E(function(){return it.take(-1)})+closed+E(function(){return it.drop(NaN)})+closed+E(function(){return (function*(){})().take(9007199254740992)})+closed+E(function(){(function*(){})().take(9007199254740991);return 'ok'})})()")))

;;; A callback returning a promise of the receiver is not wrapped again.
(deftest promise-try-no-wrap
  (is-equal "'truetruefalse'"
            (js "(function(){var p=Promise.resolve(1);class S extends Promise{}var s=S.resolve(2);return ''+(Promise.try(function(){return p})===p)+(S.try(function(){return s})===s)+(S.try(function(){return p})===p)})()")))

(deftest apply-array-arguments
  ;; Spare capacity is not an argument. The callee can change the source
  ;; array even before it reads arguments passed beyond the fourth.
  (is-equal "'0|7|123456|8'"
            (js "(() => {
              const a = [], count = (...xs) => xs.length;
              const empty = Reflect.apply(count, null, a);
              a.push(7);
              const first = Reflect.apply(x => x, null, a);
              const b = [1,2,3,4,5,6];
              function read(){ b.fill(0); return Array.from(arguments).join('') }
              const sparse = [,];
              Object.setPrototypeOf(sparse, {get 0(){return 8}});
              return [empty, first, read.apply(null,b), Reflect.apply(x=>x,null,sparse)].join('|')
            })()")))
