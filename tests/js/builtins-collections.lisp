;;;; Tests of the built-ins: collections.
;;;;
;;;; Each script ends in a string; the expected values were recorded from
;;;; Node.js (V8) and checked against the specification.  The scripts of
;;;; one test share the global object, and the microtasks run after each.

(defpackage :clairn-tests/js/builtins-collections
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-collections)

(deftest collections-map-basics
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'4a234false 1,x,NaN,0 a,2,3,4 [1,a],[x,2],[NaN,3],[0,4]'"
            (js "(function(){var m=new Map([[1,'a'],['x',2],[NaN,3],[-0,4]]);return ''+m.size+m.get(1)+m.get('x')+m.get(NaN)+m.get(0)+m.has(2)+' '+J(m.keys())+' '+J(m.values())+' '+J(m.entries())})()"))
  (is-equal "'truetruefalse1undefined3'"
            (js "(function(){var m=new Map();var r=m.set('a',1)===m;m.set('a',2);m.set('b',3);var d=m.delete('a');var d2=m.delete('a');return ''+r+d+d2+m.size+m.get('a')+m.get('b')})()"))
  (is-equal "'0false'"
            (js "(function(){var m=new Map();m.set(1,1);m.clear();return ''+m.size+m.has(1)+J(m)})()"))
  (is-equal "'12345678910111213141516undefinedundefinedundefined 16'"
            (js "(function(){var o={},f=function(){},s=Symbol('q');var m=new Map([[o,1],[f,2],[s,3],[null,4],[undefined,5],[true,6],[false,7],['1',8],[1,9],[1n,10],[1.5,11],[2147483648,12],[-Infinity,13],[Infinity,14],[1e300,15],[-1.5,16]]);return ''+m.get(o)+m.get(f)+m.get(s)+m.get(null)+m.get(undefined)+m.get(true)+m.get(false)+m.get('1')+m.get(1)+m.get(1n)+m.get(1.5)+m.get(2147483648)+m.get(-Infinity)+m.get(Infinity)+m.get(1e300)+m.get(-1.5)+m.get({})+m.get(2n)+m.get(2.5)+' '+m.size})()"))
  (is-equal "'truezztrue'"
            (js "(function(){var m=new Map();m.set(-0,'z');var k;for(var e of m.keys())k=e;return ''+Object.is(k,0)+m.get(0)+m.get(-0)+m.has(+0)})()"))
  (is-equal "'122'"
            (js "(function(){var m=new Map();var a='ab',b='a';b+='b';m.set(a,1);var long1='';var long2='';for(var i=0;i<40;i++){long1+='xy';long2=long2+'x'+'y'}m.set(long1,2);return ''+m.get(b)+m.get(long2)+m.size})()"))
  (is-equal "'12345truefalsetrue4'"
            (js "(function(){var m=new Map();m.set(0.1+0.2,1);m.set(0.3,2);m.set(1e21,3);m.set(4294967296,4);m.set(-4294967296.5,5);return ''+m.get(0.30000000000000004)+m.get(0.3)+m.get(1e21)+m.get(4294967296)+m.get(-4294967296.5)+m.delete(0.3)+m.has(0.3)+m.has(0.1+0.2)+m.size})()"))
  (is-equal "'[object Map]Map0trueMap Iteratortruefunction21'"
            (js "''+Object.prototype.toString.call(new Map())+Map.name+Map.length+(Map.prototype[Symbol.iterator]===Map.prototype.entries)+Object.getPrototypeOf(new Map().keys())[Symbol.toStringTag]+(Map[Symbol.species]===Map)+typeof Object.getOwnPropertyDescriptor(Map.prototype,'size').get+Map.prototype.set.length+Map.prototype.forEach.length"))
  (is-equal "'TypeError TypeError TypeError TypeError TypeError TypeError'"
            (js "E(function(){return Map()})+' '+E(function(){return Map.prototype.get.call({},1)})+' '+E(function(){return Map.prototype.size})+' '+E(function(){return new Map([1])})+' '+E(function(){return new Map(5)})+' '+E(function(){return Map.prototype.get.call(new Set,1)})")))

(deftest collections-map-iteration
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'1,a 3,c 4,d trueundefinedtrue'"
            (js "(function(){var m=new Map([[1,'a'],[2,'b'],[3,'c']]);var it=m.entries();var out=J(it.next().value);m.delete(2);m.set(4,'d');out+=' '+J(it.next().value)+' '+J(it.next().value);var r=it.next();out+=' '+r.done+r.value;m.set(5,'e');return out+it.next().done})()"))
  (is-equal "'1393 9,3'"
            (js "(function(){var m=new Map([[1,1],[2,2],[3,3]]);var out='';m.forEach(function(v,k,mm){out+=k;if(k==1){m.delete(2);m.set(9,9)}if(k==3&&v==3){m.delete(3);m.set(3,33)}if(k==9)m.delete(1)},null);return out+' '+J(m.keys())})()"))
  (is-equal "'78true'"
            (js "(function(){var m=new Map([[1,1],[2,2]]);var it=m.keys();it.next();m.clear();m.set(7,7);m.set(8,8);return ''+it.next().value+it.next().value+it.next().done})()"))
  (is-equal "'1false'"
            (js "(function(){var m=new Map();var it=m.values();m.set('a',1);var r=it.next();return ''+r.value+r.done})()"))
  (is-equal "'123456'"
            (js "(function(){var m=new Map([[1,1]]);var out='';var n=0;for(var [k,v] of m){out+=k;if(n++<5)m.set(k+1,v)}return out})()"))
  (is-equal "'1230'"
            (js "(function(){var m=new Map([[1,1],[2,2],[3,3]]);var out='';for(var k of m.keys()){out+=k;m.delete(k);}return out+m.size})()"))
  (is-equal "'99200true'"
            (js "(function(){var m=new Map();for(var i=0;i<100;i++)m.set(i,i);var it=m.keys();it.next();for(var i=0;i<99;i++)m.delete(i);m.set(200,1);return ''+it.next().value+it.next().value+it.next().done})()"))
  (is-equal "'objecttrueTypeErrorTypeErrorTypeError'"
            (js "(function(){var m=new Map([[1,2]]);var th;m.forEach(function(){th=this},'T');var it=m[Symbol.iterator]();return typeof th+(it[Symbol.iterator]()===it)+E(function(){return it.next.call({})})+E(function(){return it.next.call(new Set().values())})+E(function(){m.forEach(1)})})()")))

(deftest collections-map-constructor
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'1=2;3=4;2'"
            (js "(function(){var log='';var orig=Map.prototype.set;Map.prototype.set=function(k,v){log+=k+'='+v+';';return orig.call(this,k,v)};try{var m=new Map([[1,2],[3,4]]);return log+m.size}finally{Map.prototype.set=orig}})()"))
  (is-equal "'TypeError1'"
            (js "(function(){var closed=0;var it={[Symbol.iterator](){return {next(){return {value:5,done:false}},return(){closed++;return {}}}}};var r=E(function(){return new Map(it)});return r+closed})()"))
  (is-equal "'sub2ttruetrue1[object Map]'"
            (js "(function(){class M extends Map{constructor(x){super(x);this.tag='t'}get(k){return 'sub'+super.get(k)}}var m=new M([[1,2]]);return ''+m.get(1)+m.tag+(m instanceof Map)+(m instanceof M)+m.size+Object.prototype.toString.call(m)})()"))
  (is-equal "'[a,1],[b,2] 2 '"
            (js "(function(){function* g(){yield ['a',1];yield ['b',2]}var m=new Map(g());var m2=new Map(m);m.set('c',3);return J(m2)+' '+m2.size+' '+J(new Map(null))+J(new Map(undefined))})()"))
  (is-equal "'odd,even,0 1,3,5 2,4 2true'"
            (js "(function(){var m=Map.groupBy([1,2,3,4,5,-0,0],function(x,i){return x===0?x:x%2?'odd':'even'});return J(m.keys())+' '+J(m.get('odd'))+' '+J(m.get('even'))+' '+m.get(0).length+Object.is(m.keys().next().value,'odd')})()"))
  (is-equal "'2TypeError'"
            (js "(function(){var a=[[1,2],[3,4]];var m=new Map(a);var holes=[[1,1],,[2,2]];return ''+m.size+E(function(){return new Map(holes)})})()")))

(deftest collections-set-basics
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'7true1,2,3,NaN,0,1,9 truetruetruefalsetruefalse 2,3,NaN,0,1,9 [2,2],[3,3],[NaN,NaN],[0,0],[1,1],[9,9]'"
            (js "(function(){var s=new Set([1,2,3,2,1,NaN,NaN,-0,0,'1']);var r=s.add(9)===s;return ''+s.size+r+J(s)+' '+s.has(NaN)+s.has(-0)+s.has('1')+s.has(4)+s.delete(1)+s.delete(1)+' '+J(s.values())+' '+J(s.entries())})()"))
  (is-equal "'11331111 1,3,11'"
            (js "(function(){var s=new Set([1,2,3]);var out='';s.forEach(function(v,k,ss){out+=v+''+k;if(v<3)s.add(v+10);if(v==1)s.delete(2)});return out+' '+J(s)})()"))
  (is-equal "'truetrueSet0[object Set]Set Iteratortrue1'"
            (js "''+(Set.prototype.keys===Set.prototype.values)+(Set.prototype[Symbol.iterator]===Set.prototype.values)+Set.name+Set.length+Object.prototype.toString.call(new Set)+Object.getPrototypeOf(new Set().values())[Symbol.toStringTag]+(Set[Symbol.species]===Set)+Set.prototype.add.length"))
  (is-equal "'abc3h,e,l,o'"
            (js "(function(){var log='';var orig=Set.prototype.add;Set.prototype.add=function(v){log+=v;return orig.call(this,v)};try{var s=new Set('abc');return log+s.size+J(new Set('hello'))}finally{Set.prototype.add=orig}})()"))
  (is-equal "'TypeError TypeError TypeError TypeError'"
            (js "E(function(){return Set()})+' '+E(function(){return Set.prototype.has.call(new Map,1)})+' '+E(function(){return new Set(1)})+' '+E(function(){return Set.prototype.size})"))
  (is-equal "'5truetrue2'"
            (js "(function(){var s=new Set([1,2,3]);var it=s.values();it.next();s.clear();s.add(5);var r=it.next();var r2=it.next();s.add(6);return ''+r.value+r2.done+it.next().done+s.size})()"))
  (is-equal "'2,4true'"
            (js "(function(){class S2 extends Set{add(v){return super.add(v*2)}}var s=new S2([1,2]);return J(s)+(s instanceof Set)})()")))

(deftest collections-set-methods
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'1,2,3,4,5,6,7,8|3,4|1,2|1,2,5,6,7,8|3,4|5,6,7,8|5,6,7,8,1,2'"
            (js "(function(){var a=new Set([1,2,3,4]),b=new Set([3,4,5,6,7,8]);return J(a.union(b))+'|'+J(a.intersection(b))+'|'+J(a.difference(b))+'|'+J(a.symmetricDifference(b))+'|'+J(b.intersection(a))+'|'+J(b.difference(a))+'|'+J(b.symmetricDifference(a))})()"))
  (is-equal "'truefalsetruefalsetruefalsetruetruetruetrue'"
            (js "(function(){var a=new Set([1,2]),b=new Set([1,2,3]),c=new Set([7,8]);return ''+a.isSubsetOf(b)+b.isSubsetOf(a)+b.isSupersetOf(a)+a.isSupersetOf(b)+a.isDisjointFrom(c)+a.isDisjointFrom(b)+c.isDisjointFrom(b)+a.isSubsetOf(a)+new Set().isSubsetOf(a)+a.isSupersetOf(new Set())})()"))
  (is-equal "'1,2,3,5|1|2,3|falsefalsefalse size,has,keys,k,n,n,n,size,has,keys,k,n,n,n,size,has,keys,k,n,n,n,size,has,keys,size,has,keys,k,n,n,size,has,keys,k,n,'"
            (js "(function(){var log='';var like={get size(){log+='size,';return 2},get has(){log+='has,';return function(v){log+='h'+v+',';return v==1}},get keys(){log+='keys,';return function(){log+='k,';var i=0;return {next(){log+='n,';return i<2?{value:[1,5][i++],done:false}:{done:true}}}}}};var a=new Set([1,2,3]);var r=J(a.union(like));r+='|'+J(a.intersection(like));r+='|'+J(a.difference(like));r+='|'+a.isSubsetOf(like)+a.isSupersetOf(like)+a.isDisjointFrom(like);return r+' '+log})()"))
  (is-equal "'TypeErrorTypeErrorRangeErrorTypeErrorTypeErrorTypeErrorTypeError'"
            (js "(function(){var a=new Set([1]);return E(function(){return a.union([1])})+E(function(){return a.union({size:NaN,has(){},keys(){}})})+E(function(){return a.union({size:-1,has(){},keys(){}})})+E(function(){return a.union({size:1,has:1,keys(){}})})+E(function(){return a.union({size:1,has(){},keys:1})})+E(function(){return Set.prototype.union.call({},a)})+E(function(){return a.union({size:1,has(){},keys(){return 1}})})})()"))
  (is-equal "'1,2,3,9truetrue 2,3 1falsefalse'"
            (js "(function(){var a=new Set([1,2,3]);var u=a.union(new Map([[9,1]]));var m={size:Infinity,has(v){return v>1},keys(){throw 1}};return J(u)+(u instanceof Set)+(u!==a)+' '+J(a.intersection(m))+' '+J(a.difference(m))+a.isSubsetOf(m)+a.isDisjointFrom(m)})()"))
  (is-equal "'1,3,4,5|1,3,4,5'"
            (js "(function(){var a=new Set([1,2,3,4]);var evil={size:10,has(v){if(v==1){a.delete(2);a.add(5)}return true},keys(){}};return J(a.intersection(evil))+'|'+J(a)})()"))
  (is-equal "'false1false2'"
            (js "(function(){var closed=0;var a=new Set([1,2,3]);var other={size:1,has(){return true},keys(){var i=0;return {next(){return {value:i++,done:false}},return(){closed++;return {}}}}};return ''+a.isSupersetOf(other)+closed+a.isDisjointFrom(other)+closed})()")))

(deftest collections-weak
  (is-equal "'ok'"
            (js "function J(a){var s='';var i=0;for(var x of a){s+=(i++?',':'')+(typeof x==='symbol'?'sym':(x&&typeof x==='object'&&typeof x.length==='number')?'['+J(x)+']':''+x)}return s}; function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'true423truefalseundefinedtruefalsefalseundefinedtruetruefalse'"
            (js "(function(){var wm=new WeakMap();var k={},k2=function(){},k3=Symbol('s');var r=wm.set(k,1)===wm;wm.set(k2,2);wm.set(k3,3);wm.set(k,4);return ''+r+wm.get(k)+wm.get(k2)+wm.get(k3)+wm.has(k)+wm.has({})+wm.get({})+wm.delete(k)+wm.delete(k)+wm.has(k)+wm.get(k)+wm.has(k2)+wm.delete(k3)+wm.has(k3)})()"))
  (is-equal "'TypeErrorTypeErrorTypeError1falseundefinedfalseTypeErrorTypeError'"
            (js "(function(){var wm=new WeakMap();return E(function(){wm.set(1,1)})+E(function(){wm.set('a',1)})+E(function(){wm.set(Symbol.for('reg'),1)})+E(function(){wm.set(Symbol.iterator,1);return wm.get(Symbol.iterator)})+wm.has(1)+wm.get(1)+wm.delete(1)+E(function(){return WeakMap()})+E(function(){return WeakMap.prototype.get.call(new Map,{})})})()"))
  (is-equal "'fgtruefalsea10,1,lengthtrue0true'"
            (js "(function(){var k=Object.freeze({a:1});var k2=Object.preventExtensions([1,2]);var wm=new WeakMap([[k,'f'],[k2,'g']]);var ws=new WeakSet([k]);return ''+wm.get(k)+wm.get(k2)+ws.has(k)+ws.has(k2)+J(Object.keys(k))+Reflect.ownKeys(k).length+J(Reflect.ownKeys(k2))+Object.isFrozen(k)+Object.getOwnPropertySymbols(k).length+('a' in k)})()"))
  (is-equal "'190 10 '"
            (js "(function(){var k={};var maps=[];for(var i=0;i<20;i++){maps[i]=new WeakMap();maps[i].set(k,i)}var s=0;for(var i=0;i<20;i++)s+=maps[i].get(k);for(var i=0;i<20;i+=2)maps[i].delete(k);var c=0;for(var i=0;i<20;i++)if(maps[i].has(k))c++;return ''+s+' '+c+' '+J(Object.keys(k))})()"))
  (is-equal "'truetruetruefalsefalseTypeErrorfalsefalseTypeError[object WeakSet][object WeakMap]00'"
            (js "(function(){var ws=new WeakSet();var o={};var r=ws.add(o)===ws;ws.add(o);return ''+r+ws.has(o)+ws.delete(o)+ws.delete(o)+ws.has(o)+E(function(){ws.add(1)})+ws.has(1)+ws.delete('x')+E(function(){return WeakSet()})+Object.prototype.toString.call(ws)+Object.prototype.toString.call(new WeakMap)+WeakMap.length+WeakSet.length})()"))
  (is-equal "'pxfalsetruefalsetruefalse'"
            (js "(function(){var target={};var p=new Proxy(target,{get(){throw 1},has(){throw 2},defineProperty(){throw 3},getOwnPropertyDescriptor(){throw 4},ownKeys(){throw 5}});var wm=new WeakMap();wm.set(p,'px');var ws=new WeakSet([p]);return ''+wm.get(p)+wm.has(target)+ws.has(p)+ws.has(target)+wm.delete(p)+wm.has(p)})()"))
  (is-equal "'truetrueTypeErrorTypeErrorTypeError[object WeakRef]1TypeError'"
            (js "(function(){var o={};var wr=new WeakRef(o);var s=Symbol();return ''+(wr.deref()===o)+(new WeakRef(s).deref()===s)+E(function(){return new WeakRef(1)})+E(function(){return WeakRef({})})+E(function(){return new WeakRef(Symbol.for('x'))})+Object.prototype.toString.call(wr)+WeakRef.length+E(function(){return WeakRef.prototype.deref.call({})})})()"))
  (is-equal "'undefinedtruefalsefalseTypeErrorTypeErrorTypeErrorTypeErrorTypeErrorTypeError[object FinalizationRegistry]1'"
            (js "(function(){var fr=new FinalizationRegistry(function(){});var t={},tok={};var r=fr.register(t,'held',tok);fr.register({},1,tok);fr.register({},2);return ''+r+fr.unregister(tok)+fr.unregister(tok)+fr.unregister({})+E(function(){fr.register(t,t)})+E(function(){fr.register(1,2)})+E(function(){fr.register({},1,5)})+E(function(){fr.unregister(1)})+E(function(){return new FinalizationRegistry(1)})+E(function(){return FinalizationRegistry(function(){})})+Object.prototype.toString.call(fr)+FinalizationRegistry.length})()"))
  (is-equal "'11object51true'"
            (js "(function(){var wm=new WeakMap();var o={};return ''+wm.getOrInsert(o,1)+wm.getOrInsert(o,2)+wm.getOrInsertComputed({},function(k){return typeof k})+new Map().getOrInsert('a',5)+new Map([['a',1]]).getOrInsertComputed('a',function(){return 9})+new Map().getOrInsertComputed(-0,function(k){return Object.is(k,0)})})()")))
