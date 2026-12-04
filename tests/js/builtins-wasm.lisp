;;;; Tests of the built-ins: WebAssembly.  The expected values of WASM-MEMORY
;;;; were recorded from Chrome; the others follow the specification (the
;;;; modules are assembled byte by byte in the scripts).

(defpackage :clairn-tests/js/builtins-wasm
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-wasm)

(deftest wasm-memory
  (is-equal "'ok'"
            (js "function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'object[object WebAssembly][object WebAssembly.Memory]65536true1'"
            (js "(function(){var m=new WebAssembly.Memory({initial:1});return typeof WebAssembly+Object.prototype.toString.call(WebAssembly)+Object.prototype.toString.call(m)+m.buffer.byteLength+(m.buffer===m.buffer)+WebAssembly.Memory.length})()"))
  (is-equal "'1,2,true,131072,7,2,RangeError,false'"
            (js "(function(){var m=new WebAssembly.Memory({initial:1,maximum:3});var b=m.buffer;new Uint8Array(b)[5]=7;var r=[m.grow(1)];r.push(m.grow(0));r.push(b.detached);r.push(m.buffer.byteLength);r.push(new Uint8Array(m.buffer)[5]);r.push(m.grow(0));r.push(E(function(){return m.grow(2)}));r.push(m.buffer.detached);return r.join()})()"))
  (is-equal "'TypeError,TypeError,false,TypeError,TypeError,RangeError,RangeError,TypeError,TypeError,true'"
            (js "(function(){var m=new WebAssembly.Memory({initial:1});var b=m.buffer;var r=[E(function(){return b.transfer()}),E(function(){return b.transferToFixedLength()}),b.detached];try{structuredClone(b,{transfer:[b]})}catch(e){r.push(e.name)}r.push(E(function(){return WebAssembly.Memory({initial:1})}),E(function(){return new WebAssembly.Memory({initial:65537})}),E(function(){return new WebAssembly.Memory({initial:2,maximum:1})}),E(function(){return new WebAssembly.Memory({})}),E(function(){return new WebAssembly.Memory({initial:-1})}),structuredClone(b).byteLength===65536);return r.join()})()")))

;; The instructions on numbers and memory, traps, calls.
(deftest wasm-numeric
  (is-equal "'ok'"
            (js "function E(f){try{return String(f())}catch(e){return e.constructor.name+':'+e.message}}; function L(n){var r=[];do{var b=n&127;n>>>=7;if(n)b|=128;r.push(b)}while(n);return r}; function S(id,c){return [id].concat(L(c.length),c)}; function W(p,r,body,loc,imp){loc=loc||[];var t=S(1,[imp?2:1,0x60].concat(L(p.length),p,L(r.length),r,imp?[0x60,1,0x7f,1,0x7f]:[]));var g=[L(loc.length)[0]];loc.forEach(function(x){g.push(1,x)});var c=g.concat(body,[0x0b]);var bytes=[0,97,115,109,1,0,0,0].concat(t,imp?S(2,[1,1,109,1,104,0,1]):[],S(3,[1,0]),S(5,[1,0,1]),S(7,[2,1,0x66,0,imp?1:0,1,0x6d,2,0]),S(10,[1].concat(L(c.length),c)));return new WebAssembly.Instance(new WebAssembly.Module(new Uint8Array(bytes)),imp).exports}; 'ok'"))
  (is-equal "'3,-3,RuntimeError:divide by zero,RuntimeError:divide result unrepresentable'"
            (js "var d=W([0x7f,0x7f],[0x7f],[0x20,0,0x20,1,0x6d]).f; [d(7,2),d(-7,2),E(()=>d(1,0)),E(()=>d(-2147483648,-1))].join()"))
  (is-equal "'-9223372036854775808,-2,TypeError:Cannot convert 1 to a BigInt'"
            (js "var a=W([0x7e,0x7e],[0x7e],[0x20,0,0x20,1,0x7c]).f; [a(2n**63n-1n,1n),a(-1n,-1n),E(()=>a(1,2))].join()"))
  (is-equal "'true,1.9999999360571385e+38,NaN'"
            (js "var f=W([0x7d,0x7d],[0x7d],[0x20,0,0x20,1,0x92]).f; [f(0.1,0.2)===Math.fround(Math.fround(0.1)+Math.fround(0.2)), f(1e38,1e38), f(NaN,1)].join()"))
  (is-equal "'55,6765'"
            (js "var fib=W([0x7f],[0x7f],[0x20,0,0x41,2,0x48,0x04,0x7f,0x20,0,0x05,0x20,0,0x41,1,0x6b,0x10,0,0x20,0,0x41,2,0x6b,0x10,0,0x6a,0x0b]).f; [fib(10),fib(20)].join()"))
  (is-equal "'100,RangeError:Maximum call stack size exceeded'"
            (js "var r=W([0x7f],[0x7f],[0x20,0,0x45,0x04,0x40,0x41,0,0x0f,0x0b,0x20,0,0x41,1,0x6b,0x10,0,0x41,1,0x6a]).f; [r(100),E(()=>r(100000000))].join()"))
  (is-equal "'10,11,12,12,12'"
            (js "var bt=W([0x7f],[0x7f],[0x02,0x40,0x02,0x40,0x02,0x40,0x20,0,0x0e,2,0,1,2,0x0b,0x41,10,0x0f,0x0b,0x41,11,0x0f,0x0b,0x41,12]).f; [bt(0),bt(1),bt(2),bt(3),bt(-1)].join()"))
  (is-equal "'-1,52,-1'"
            (js "var m=W([0x7f],[0x7e],[0x41,0,0x20,0,0x36,2,0,0x41,0,0x30,0,0]).f; [m(255),m(0x1234),m(-1)].join()"))
  (is-equal "'0,0,RuntimeError:memory access out of bounds,RuntimeError:memory access out of bounds'"
            (js "var m2=W([0x7f],[0x7f],[0x20,0,0x28,2,0]).f; [m2(0),m2(65532),E(()=>m2(65533)),E(()=>m2(-1))].join()"))
  (is-equal "'1,-1,RuntimeError:float unrepresentable in integer range,RuntimeError:float unrepresentable in integer range,-2147483648'"
            (js "var t=W([0x7c],[0x7f],[0x20,0,0xaa]).f; [t(1.9),t(-1.9),E(()=>t(2147483648)),E(()=>t(NaN)),t(-2147483648.9)].join()"))
  (is-equal "'-1,0,0,1'"
            (js "var ts=W([0x7c],[0x7e],[0x20,0,0xfc,7]).f; [ts(1e20),ts(-5),ts(NaN),ts(1.5)].join()"))
  (is-equal "'18446744073709552000,16777216,16777220,9007199254740992'"
            (js "var cv=W([0x7e],[0x7d],[0x20,0,0xb5]).f; [cv(-1n),cv(16777217n),cv(16777219n),cv(9007199254740993n)].join()"))
  (is-equal "'2,4,true,4503599627370497,-Infinity'"
            (js "var nr=W([0x7c],[0x7c],[0x20,0,0x9e]).f; [nr(2.5),nr(3.5),Object.is(nr(-0.5),-0),nr(4503599627370497),nr(-Infinity)].join()"))
  (is-equal "'64,32,32,32'"
            (js "var cz=W([0x7f],[0x7f],[0x20,0,0x67,0x20,0,0x68,0x6a,0x20,0,0x69,0x6a]).f; [cz(0),cz(1),cz(-1),cz(0x80000000)].join()"))
  (is-equal "'3,2,591751041'"
            (js "var rl=W([0x7f,0x7f],[0x7f],[0x20,0,0x20,1,0x77]).f; [rl(0x80000001,1),rl(1,33),rl(0x12345678,4)].join()"))
  (is-equal "'NaN,true,-Infinity'"
            (js "var mn=W([0x7c,0x7c],[0x7c],[0x20,0,0x20,1,0xa4]).f; [mn(1,NaN),Object.is(mn(0,-0),-0),mn(-Infinity,3)].join()"))
  (is-equal "'-3,3,NaN'"
            (js "var cs=W([0x7c,0x7c],[0x7c],[0x20,0,0x20,1,0xa6]).f; [cs(3,-0),cs(-3,1),cs(NaN,-1)].join()"))
  (is-equal "'1065353216,-2147483648,2139095040'"
            (js "var ri=W([0x7d],[0x7f],[0x20,0,0xbc]).f; [ri(1),ri(-0),ri(Infinity)].join()"))
  (is-equal "'1,0'"
            (js "var rf=W([0x7e],[0x7c],[0x20,0,0xbf]).f; [rf(4607182418800017408n),rf(-9223372036854775808n)].join()"))
  (is-equal "'9223372036854775807,3,RuntimeError:divide by zero'"
            (js "var ds=W([0x7e,0x7e],[0x7e],[0x20,0,0x20,1,0x80]).f; [ds(-1n,2n),ds(10n,3n),E(()=>ds(1n,0n))].join()"))
  (is-equal "'15,-1,16'"
            (js "var sh=W([0x7e,0x7e],[0x7e],[0x20,0,0x20,1,0x88]).f; [sh(-1n,60n),sh(-1n,64n),sh(256n,68n)].join()"))
  (is-equal "44"
            (js "var h=W([0x7f],[0x7f],[0x20,0,0x10,0,0x20,0,0x6a],[],{m:{h:function(x){return x*10}}}).f; h(4)"))
  (is-equal "'-128,127,-1'"
            (js "var sx=W([0x7f],[0x7f],[0x20,0,0xc0]).f; [sx(0x80),sx(0x7f),sx(0x1ff)].join()"))
  (is-equal "'55,705082704'"
            (js "var lp=W([0x7f],[0x7f],[0x41,0,0x21,1,0x03,0x40,0x20,1,0x20,0,0x6a,0x21,1,0x20,0,0x41,1,0x6b,0x22,0,0x0d,0,0x0b,0x20,1],[0x7f]).f; [lp(10),lp(100000)].join()"))
  (is-equal "'65793,16777215,RuntimeError:unreachable'"
            (js "var fl=W([0x7f],[0x7f],[0x41,0,0x20,0,0x41,3,0xfc,11,0,0x41,0,0x28,2,0]).f; [fl(1),fl(255),E(()=>W([],[],[0x41,0,0x41,0,0x41,0,0xfc,11,0,0x00]).f())].join()"))
  (is-equal "'-2048,RuntimeError:float unrepresentable in integer range,RuntimeError:float unrepresentable in integer range'"
            (js "var u64=W([0x7c],[0x7e],[0x20,0,0xb1]).f; [u64(18446744073709549568),E(()=>u64(18446744073709551616)),E(()=>u64(-1))].join()")))

;; Tables, globals, segments, the start function, imports, the promises.
(deftest wasm-module-api
  (is-equal "'ok'"
            (js "function E(f){try{return String(f())}catch(e){return e.constructor.name}}; function L(n){var r=[];do{var b=n&127;n>>>=7;if(n)b|=128;r.push(b)}while(n);return r}; function S(id,c){return [id].concat(L(c.length),c)}; function M(){var b=[0,97,115,109,1,0,0,0];for(var i=0;i<arguments.length;i++)b=b.concat(arguments[i]);return new Uint8Array(b)}; function I(b,imp){return new WebAssembly.Instance(new WebAssembly.Module(b),imp).exports}; 'ok'"))
  (is-equal "'42,RuntimeError,RuntimeError,42,true,0,2,42,RuntimeError,2,4,'"
            (js "var T=M(S(1,[2,0x60,1,0x7f,1,0x7f,0x60,0,1,0x7f]),S(3,[2,1,0]),S(4,[1,0x70,0,2]),S(7,[2,1,102,0,1,1,116,1,0]),S(9,[1,0,0x41,0,0x0b,1,0]),S(10,[2,4,0,0x41,42,0x0b,7,0,0x20,0,0x11,1,0,0x0b])); var x=I(T); var r=[x.f(0),E(()=>x.f(1)),E(()=>x.f(5)),x.t.get(0)(),x.t.get(0)===x.t.get(0),x.t.get(0).name,x.t.length]; x.t.set(1,x.t.get(0)); r.push(x.f(1)); x.t.set(1,x.f); r.push(E(()=>x.f(1)),x.t.grow(2),x.t.length,x.t.get(3)); r.join()"))
  (is-equal "'15,22,true,8,true,'"
            (js "var G=M(S(1,[2,0x60,0,0,0x60,0,1,0x7f]),S(3,[2,0,1]),S(5,[1,0,1]),S(6,[1,0x7f,1,0x41,5,0x0b]),S(7,[2,1,103,3,0,1,102,0,1]),S(8,[0]),S(10,[2,9,0,0x23,0,0x41,10,0x6a,0x24,0,0x0b,10,0,0x41,0,0x2d,0,0,0x23,0,0x6a,0x0b]),S(11,[1,0,0x41,0,0x0b,2,7,8])); var y=I(G); var r=[y.g.value,y.f(),y.g instanceof WebAssembly.Global]; y.g.value=1; r.push(y.f(),Object.isFrozen(y),Object.getPrototypeOf(y)); r.join()"))
  (is-equal "'RuntimeError,true,false,CompileError'"
            (js "var Bad=M(S(1,[1,0x60,0,0]),S(5,[1,0,1]),S(11,[1,0,0x41,0xff,0xff,3,0x0b,2,7,8])); [E(()=>I(Bad)),WebAssembly.validate(Bad),WebAssembly.validate(new Uint8Array([0,97,115,109,2,0,0,0])),E(()=>new WebAssembly.Module(new Uint8Array([1,2,3])))].join()"))
  (is-equal "'started'"
            (js "var out=[]; WebAssembly.instantiate(G).then(r=>out.push(r.module instanceof WebAssembly.Module,r.instance.exports.f())); WebAssembly.compile(new Uint8Array([1])).catch(e=>out.push(e.constructor.name)); WebAssembly.instantiate(new WebAssembly.Module(G)).then(i=>out.push(i instanceof WebAssembly.Instance)); 'started'"))
  (is-equal "'CompileError,true,true,22'"
            (js "out.join()"))
  (is-equal "'true,3,-1'"
            (js "var V=M(S(1,[1,0x60,1,0x7f,2,0x7f,0x7e]),S(3,[1,0]),S(7,[1,1,102,0,0]),S(10,[1,6,0,0x20,0,0x42,0x7f,0x0b].concat([]))); var v=I(V).f(3); [Array.isArray(v),v[0],v[1]].join()"))
  (is-equal "'7,5'"
            (js "var C=M(S(1,[1,0x60,1,0x7f,1,0x7f]),S(3,[1,0]),S(7,[1,1,102,0,0]),S(10,[1,14,0,0x02,0x7f,0x41,5,0x41,7,0x20,0,0x0d,0,0x1a,0x0b,0x0b])); var c=I(C).f; [c(1),c(0)].join()"))
  (is-equal "'8,10,1,LinkError,TypeError'"
            (js "var Imp=M(S(1,[1,0x60,1,0x7f,1,0x7f]),S(2,[1,1,109,1,104,0,0]),S(7,[1,1,102,0,0])); var h=I(Imp,{m:{h:function(x){return x*2}}}).f; var h2=I(Imp,{m:{h:h}}).f; [h(4),h2(5),h.length,E(()=>I(Imp,{m:{h:1}})),E(()=>I(Imp))].join()"))
  (is-equal "'2,23,TypeError'"
            (js "var Q=M(S(1,[1,0x60,1,0x7f,1,0x7f]),S(2,[1,1,109,1,104,0,0]),S(3,[1,0]),S(7,[1,1,102,0,1]),S(10,[1,9,0,0x20,0,0x10,0,0x41,1,0x6a,0x0b])); var q=I(Q,{m:{h:function(x){if(x>0)return q(x-1)*2;return 1}}}).f; [q(0),q(3),E(()=>I(Q,{m:{h:function(){throw new TypeError('x')}}}).f(1))].join()")))
