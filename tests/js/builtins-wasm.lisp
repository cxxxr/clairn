;;;; Tests of the built-ins: WebAssembly.  The expected values of WASM-MEMORY
;;;; were recorded from Chrome; the others follow the specification (the
;;;; modules are assembled byte by byte in the scripts).

(defpackage :clairn-tests/js/builtins-wasm
  (:use :cl :clairn/util :clairn/test)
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
  (is-equal "'-2147483648,2147483648,-1,4294967295'"
            (js "var signed=W([0x7f],[0x7c],[0x20,0,0xb7]).f, unsigned=W([0x7f],[0x7c],[0x20,0,0xb8]).f;
                 [signed(-2147483648),unsigned(-2147483648),signed(-1),unsigned(-1)].join()"))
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
  ;; Rounding a value just inside the integral range can reach either endpoint.
  (is-equal "'4503599627370496,-4503599627370496,true,true'"
            (js "var edge=4503599627370495.5;
                 [nr(edge),nr(-edge),Object.is(nr(-0),-0),Number.isNaN(nr(NaN))].join()"))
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
  (is-equal "'0,-9223372036854775808,-4616189618054758400,1,-1'"
            (js "var bits=W([0x7c],[0x7e],[0x20,0,0xbd]).f;
                 var roundTrip=W([0x7e],[0x7e],[0x20,0,0xbf,0xbd]).f;
                 [bits(0),bits(-0),bits(-1),roundTrip(1n),roundTrip(-1n)].join()"))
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
  ;; the initial value of a global from the globals before it (imported or
  ;; not); one after it is unknown
  (is-equal "'12,CompileError'"
            (js "var GG=M(S(2,[1,1,109,1,103,3,0x7f,0]),S(6,[2,0x7f,0,0x23,0,0x41,1,0x6a,0x0b,0x7f,0,0x23,1,0x41,2,0x6c,0x0b]),S(7,[1,1,104,3,2])); [I(GG,{m:{g:5}}).h.value,E(()=>new WebAssembly.Module(M(S(6,[2,0x7f,0,0x23,1,0x0b,0x7f,0,0x41,0,0x0b]))))].join()"))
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

(defparameter *wb*
  "function E(f){try{return String(f())}catch(e){return e.constructor.name}}; function L(n){var r=[];do{var b=n&127;n>>>=7;if(n)b|=128;r.push(b)}while(n);return r}; function S(id,c){return [id].concat(L(c.length),c)}; function V(a){var r=L(a.length);a.forEach(function(x){r=r.concat(x)});return r}; function N(s){var n=[];for(var i=0;i<s.length;i++)n.push(s.charCodeAt(i));return L(n.length).concat(n)}; function WB(o){var b=[0,97,115,109,1,0,0,0].concat(S(1,V(o.types)));if(o.imports)b=b.concat(S(2,V(o.imports)));b=b.concat(S(3,V(o.funcs.map(function(f){return L(f[0])}))));if(o.tags)b=b.concat(S(13,V(o.tags.map(function(t){return [0,t]}))));b=b.concat(S(7,V(o.exports.map(function(e){return N(e[0]).concat([e[1]],L(e[2]))}))),S(10,V(o.funcs.map(function(f){var c=V((f[1]||[]).map(function(t){return [1].concat(t)})).concat(f[2],[0x0b]);return L(c.length).concat(c)}))));return new WebAssembly.Instance(new WebAssembly.Module(new Uint8Array(b)),o.env).exports}; "
  "The JS that defines E (a call, or the name of the error it throws) and WB,
which assembles and instantiates a module of the types, imports, tags,
functions and exports it is given.")

;; GC (structures, arrays, i31, casts), the exceptions with Tag and Exception,
;; tail calls, call_ref and the SIMD that compilers of Lisp use.  The expected
;; values were recorded from V8 (Node 24).
(deftest wasm-gc-and-exceptions
  (is-equal "'ok'"
            (js (format nil "~A'ok'" *wb*)))
  ;; A subtype extends a one-field prefix. Write through the supertype,
  ;; sign-extend a packed second field and check independent default tails.
  (is-equal "'42,0,6,1'"
            (js "var Structs=WB({types:[
              [0x50,0,0x5f,1,0x7f,1],
              [0x4f,1,0,0x5f,3,0x7f,1,0x78,1,0x7f,1],
              [0x5f,2,0x7f,0,0x7f,0], [0x5e,0x7f,1], [0x60,0,1,0x7f]],
              funcs:[[4,[[0x63,1]],[
                0x41,0,0x41,0x7f,0x41,3,0xfb,0,1,0x21,0,
                0x20,0,0x41,40,0xfb,5,0,0,
                0x20,0,0xfb,2,0,0,0x20,0,0xfb,3,1,1,0x6a,0x20,0,0xfb,2,1,2,0x6a]],
                [4,[],[0xfb,1,1,0x41,9,0xfb,5,1,2,0xfb,1,1,0xfb,2,1,2]],
                [4,[],[0x41,5,0x41,6,0xfb,0,2,0xfb,2,2,1]],
                [4,[],[0x41,7,0xfb,8,3,1,0xfb,15]]],
              exports:[['sub',0,0],['zero',0,1],['pair',0,2],['len',0,3]]});
              [Structs.sub(),Structs.zero(),Structs.pair(),Structs.len()].join()"))
  ;; The same value matches both its final type and the non-final
  ;; parent. The nullable variant additionally accepts a null reference.
  (is-equal "'7,4'"
            (js "var Casts=WB({types:[[0x50,0,0x5f,0],[0x4f,1,0,0x5f,1,0x7f,0],
                  [0x60,0,1,0x64,1],[0x60,1,0x6e,1,0x7f]],
                funcs:[[2,[],[0xfb,1,1]],[3,[],[
                  0x20,0,0xfb,20,0,0x20,0,0xfb,20,1,0x41,2,0x6c,0x6a,
                  0x20,0,0xfb,21,1,0x41,4,0x6c,0x6a]]],
                exports:[['make',0,0],['test',0,1]]});
                [Casts.test(Casts.make()),Casts.test(null)].join()"))
  ;; The float field must preserve negative zero through new, set and get.
  (is-equal "'true,true,1.25,0,true'"
            (js "var Floats=WB({types:[[0x5f,1,0x7c,1],[0x5f,1,0x7d,0],
                  [0x60,1,0x7c,1,0x7c],[0x60,1,0x7d,1,0x7d],[0x60,0,1,0x7c]],
                funcs:[[2,[[0x63,0]],[0xfb,1,0,0x21,1,0x20,1,0x20,0,0xfb,5,0,0,0x20,1,0xfb,2,0,0]],
                  [3,[],[0x20,0,0xfb,0,1,0xfb,2,1,0]],[4,[],[0xfb,1,0,0xfb,2,0,0]]],
                exports:[['double',0,0],['single',0,1],['zero',0,2]]});
                [Object.is(Floats.double(-0),-0),Object.is(Floats.single(-0),-0),
                 Floats.double(1.25),Floats.zero(),Number.isNaN(Floats.single(NaN))].join()"))
  (is-equal "'42,3254,RuntimeError,-1,-1073741824,2147483647,4,2,1,0,0,0,RuntimeError,object,,0'"
            (js "var G=WB({types:[[0x5f,1,0x7f,1],[0x5e,0x78,1],[0x60,0,1,0x7f],[0x60,1,0x7f,1,0x7f],[0x60,1,0x6e,1,0x7f],[0x60,0,1,0x64,0]], funcs:[[2,[[0x63,0]],[0xfb,1,0,0x21,0,0x20,0,0x41,41,0xfb,5,0,0,0x20,0,0xfb,2,0,0,0x41,1,0x6a]], [3,[[0x63,1]],[0x41,0x7f,0x20,0,0xfb,6,1,0x21,1,0x20,1,0x41,0,0xfb,13,1,0x20,1,0xfb,15,0x41,0xe8,0x07,0x6c,0x6a,0x20,1,0x41,0,0xfb,12,1,0x6a]], [3,[],[0x20,0,0xfb,28,0xfb,29]], [3,[],[0x20,0,0xfb,28,0xfb,30]], [4,[],[0x20,0,0xfb,20,0,0x41,4,0x6c,0x20,0,0xfb,20,0x6c,0x41,2,0x6c,0x6a,0x20,0,0xd1,0x6a]], [5,[],[0xfb,1,0]], [4,[],[0x20,0,0xfb,22,0,0xfb,2,0,0]]], exports:[['s',0,0],['a',0,1],['i',0,2],['iu',0,3],['c',0,4],['mk',0,5],['cc',0,6]]}); [G.s(),G.a(3),E(()=>G.a(0)),G.i(-1),G.i(0x40000000),G.iu(-1),G.c(G.mk()),G.c(5),G.c(null),G.c({}),G.c('x'),G.cc(G.mk()),E(()=>G.cc(5)),typeof G.mk(),Object.getPrototypeOf(G.mk()),Object.keys(G.mk()).length].join()"))
  (is-equal "'42,true,true,false,5,7,Error,true,Exception,9,true,TypeError,3'"
            (js "var tag=new WebAssembly.Tag({parameters:['i32']}); var thrown; var X=WB({types:[[0x60,1,0x7f,0],[0x60,1,0x7f,1,0x7f],[0x60,0,0],[0x60,0,1,0x7f]], imports:[[1,109,1,104,0,2],[1,109,1,116,4,0,0]], tags:[0], funcs:[[1,[],[0x02,0x7f,0x1f,0x7f,1,0x00,0,0,0x20,0,0x08,0,0x0b,0x0b,0x41,1,0x6a]], [0,[],[0x20,0,0x08,1]], [3,[],[0x02,0x7f,0x1f,0x7f,1,0x00,0,0,0x10,0,0x41,0,0x0b,0x0b]], [2,[],[0x02,0x69,0x1f,0x40,1,0x03,0,0x10,0,0x00,0x0b,0x00,0x0b,0x0a]], [3,[],[0x02,0x40,0x1f,0x40,1,0x02,0,0x41,0x00,0x08,1,0x0b,0x0b,0x41,9]]], exports:[['t',0,1],['u',0,2],['g',0,3],['r',0,4],['k',0,5],['tag',4,1]], env:{m:{h:function(){throw thrown},t:tag}}}); var e1; try{X.u(5)}catch(e){e1=e}; thrown=new WebAssembly.Exception(tag,[7]); var g1=X.g(); thrown=new Error('x'); var g2=E(X.g); var r1; try{X.r()}catch(e){r1=e===thrown}; thrown=new WebAssembly.Exception(X.tag,[3]); var g3=E(X.g); [X.t(41),e1 instanceof WebAssembly.Exception,e1.is(X.tag),e1.is(tag),e1.getArg(X.tag,0),g1,g2,r1,g3,X.k(),X.tag instanceof WebAssembly.Tag,E(()=>new WebAssembly.Exception(tag,[])),new WebAssembly.Exception(tag,[2**32+3]).getArg(tag,0)].join()"))
  (is-equal "'1000000,42,RuntimeError,4,-8589934591,8'"
            (js "var T=WB({types:[[0x60,2,0x7f,0x7f,1,0x7f],[0x60,1,0x7f,1,0x7f],[0x60,0,1,0x7e]], funcs:[[0,[],[0x20,0,0x45,0x04,0x40,0x20,1,0x0f,0x0b,0x20,0,0x41,1,0x6b,0x20,1,0x41,1,0x6a,0x12,0]], [1,[],[0x20,0,0x41,2,0x6c]], [1,[],[0x20,0,0xd2,1,0x14,1]], [1,[],[0x20,0,0xd0,1,0x14,1]], [2,[],[0xfd,12,1,0,0,0,0,0,0,0,2,0,0,0,0,0,0,0,0xfd,12,1,0,0,0,0,0,0,0,2,0,0,0,0,0,0,0,0xfd,0xce,1,0xfd,29,1]], [2,[],[0xfd,12,255,255,255,255,2,0,0,0,0,0,0,0,0,0,0,0,0xfd,12,255,255,255,255,3,0,0,0,0,0,0,0,0,0,0,0,0xfd,0xde,1,0xfd,29,0]], [2,[],[0xfd,12,0,0,0,0,0,0,0,128,0,0,0,0,0,0,0,0,0x41,60,0xfd,0xcd,1,0xfd,29,0]]], exports:[['n',0,0],['dbl',0,1],['cr',0,2],['cn',0,3],['add',0,4],['mul',0,5],['shr',0,6]]}); [T.n(1000000,0),T.cr(21),E(()=>T.cn(1)),T.add(),T.mul(),T.shr()].join()")))

;; The code compiled to closures (wasm-compile.lisp): a loop, the values on
;; the stack under a call and a branch, several results, a local set while
;; its old value is on the stack, an exception through the calls and the
;; try_table that do not catch it, a trap and the overflow of the stack that
;; no handler catches.  The expected values were recorded from V8 (Node 24).
(deftest wasm-compiled-code
  (js *wb*)
  (is-equal "'6,705082704,1005,1002,RuntimeError,100,RangeError,96,1015,1010,-1'"
            (js "var C=WB({types:[[0x60,1,0x7f,1,0x7f],[0x60,2,0x7f,0x7f,1,0x7f],[0x60,1,0x7f,2,0x7f,0x7f],[0x60,1,0x7f,0]], tags:[3,3], funcs:[[0,[0x7f],[0x03,0x40,0x20,1,0x20,0,0x6a,0x21,1,0x20,0,0x41,1,0x6b,0x22,0,0x0d,0,0x0b,0x20,1]], [3,[],[0x20,0,0x45,0x04,0x40,0x00,0x0b,0x20,0,0x41,0,0x48,0x04,0x40,0x20,0,0x08,1,0x0b,0x20,0,0x08,0]], [0,[],[0x41,7,0x02,0x7f,0x1f,0x7f,1,0x00,1,0,0x20,0,0x10,1,0x41,0,0x0b,0x0b,0x6a]], [0,[],[0x02,0x7f,0x1f,0x7f,1,0x00,0,0,0x20,0,0x10,2,0x0b,0x0b,0x41,0xe8,0x07,0x6a]], [0,[],[0x02,0x40,0x1f,0x40,1,0x02,0,0x20,0,0x10,3,0x0f,0x0b,0x0b,0x41,0x7f]], [0,[],[0x20,0,0x45,0x04,0x40,0x41,0,0x0f,0x0b,0x02,0x40,0x1f,0x40,1,0x02,0,0x20,0,0x41,1,0x6b,0x10,5,0x41,1,0x6a,0x0f,0x0b,0x0b,0x41,0x7f]], [2,[],[0x20,0,0x41,1,0x6a,0x20,0,0x41,2,0x6c]], [0,[],[0x41,0xe4,0x00,0x20,0,0x10,6,0x6b,0x6a]], [0,[],[0x41,0xe8,0x07,0x02,0x7f,0x02,0x7f,0x41,10,0x20,0,0x0e,1,0,1,0x0b,0x41,5,0x6a,0x0b,0x6a]], [0,[],[0x20,0,0x20,0,0x41,1,0x6a,0x21,0,0x20,0,0x6b]]], exports:[['sum',0,0],['th',0,4],['d',0,5],['mv',0,7],['bt',0,8],['ord',0,9]]}); [C.sum(3),C.sum(100000),C.th(5),C.th(-5),E(()=>C.th(0)),C.d(100),E(()=>C.d(1e8)),C.mv(5),C.bt(0),C.bt(1),C.ord(5)].join()"))
  ;; 100000 call_ref in a row, each calling the function the previous returned
  (is-equal "'7,7'"
            (js "var body=[0xd2,0]; for(var i=0;i<100000;i++)body.push(0x14,0); body.push(0x1a,0x41,7); var R=WB({types:[[0x60,0,1,0x64,0],[0x60,0,1,0x7f]], funcs:[[0,[],[0xd2,0]],[1,[],body]], exports:[['f',0,0],['g',0,1]]}); [R.g(),R.g()].join()")))

;; The functions compiled by the Lisp (wasm-native.lisp), from their first
;; call (at once, not on another thread): the tests above again, a deep
;; recursion and a mutual tail recursion a million deep.
(deftest wasm-native-code
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 0)
        (clairn/js/wasm-compile:*wasm-native-later* nil))
    (wasm-numeric)
    (wasm-gc-and-exceptions)
    (wasm-compiled-code)
    (js *wb*)
    (is-equal "'125250,RangeError,1,0'"
              (js "var N=WB({types:[[0x60,1,0x7f,1,0x7f]], funcs:[[0,[],[0x20,0,0x45,0x04,0x7f,0x41,0,0x05,0x20,0,0x20,0,0x41,1,0x6b,0x10,0,0x6a,0x0b]], [0,[],[0x20,0,0x45,0x04,0x40,0x41,0,0x0f,0x0b,0x20,0,0x41,1,0x6b,0x12,2]], [0,[],[0x20,0,0x45,0x04,0x40,0x41,1,0x0f,0x0b,0x20,0,0x41,1,0x6b,0x12,1]]], exports:[['sum',0,0],['odd',0,1]]}); [N.sum(500),E(()=>N.sum(100000)),N.odd(1000001),N.odd(1000000)].join()"))))

;; The same, the functions compiled on another thread: they run compiled to
;; closures until then (and a function that a compiled one tail calls is
;; compiled at once).
(deftest wasm-native-code-later
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 0)
        (clairn/js/wasm-compile:*wasm-native-later* t))
    (wasm-compiled-code)
    (js *wb*)
    (is-equal "'125250,RangeError,1,0,1,0'"
              (js "var N=WB({types:[[0x60,1,0x7f,1,0x7f]], funcs:[[0,[],[0x20,0,0x45,0x04,0x7f,0x41,0,0x05,0x20,0,0x20,0,0x41,1,0x6b,0x10,0,0x6a,0x0b]], [0,[],[0x20,0,0x45,0x04,0x40,0x41,0,0x0f,0x0b,0x20,0,0x41,1,0x6b,0x12,2]], [0,[],[0x20,0,0x45,0x04,0x40,0x41,1,0x0f,0x0b,0x20,0,0x41,1,0x6b,0x12,1]]], exports:[['sum',0,0],['odd',0,1]]}); var r=[N.sum(500),E(()=>N.sum(100000)),N.odd(1000001),N.odd(1000000)]; for(var i=0;i<200;i++){N.odd(1001);N.sum(50);} r.push(N.odd(1000001),N.odd(1000000)); r.join()"))))

(deftest wasm-mixed-calls
  ;; Warm up the subtraction before its caller, then pass two expressions
  ;; from a caller that is still running as closures.
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 1)
        (clairn/js/wasm-compile:*wasm-native-later* nil))
    (js *wb*)
    (is-equal "'7,7,11,11'"
              (js "var M=WB({types:[[0x60,2,0x7f,0x7f,1,0x7f]],
                funcs:[[0,[],[0x20,0,0x20,1,0x6b]],
                       [0,[],[0x20,0,0x41,2,0x6c,0x20,1,0x41,1,0x6a,0x10,0]]],
                exports:[['sub',0,0],['call',0,1]]});
                [M.sub(9,2),M.sub(9,2),M.call(8,4),M.call(8,4)].join()"))))

(deftest wasm-large-background-function
  ;; The closure runner must still work after the background compiler
  ;; declines a large body, including subsequent calls.
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 0)
        (clairn/js/wasm-compile:*wasm-native-later* t))
    (js *wb*)
    (is-equal "'1803,1804'"
              (js "var body=[0x20,0]; for(var i=0;i<1800;i++)body.push(0x41,1,0x6a);
                var M=WB({types:[[0x60,1,0x7f,1,0x7f]],funcs:[[0,[],body]],exports:[['f',0,0]]});
                [M.f(3),M.f(4)].join()"))))

(deftest wasm-small-direct-calls
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 0)
        (clairn/js/wasm-compile:*wasm-native-later* nil))
    (js *wb*)
    ;; A noncommutative operation makes argument order observable, including
    ;; when the leaf traps and the caller is invoked again.
    (is-equal "'3,RuntimeError,2'"
              (js "var D=WB({types:[[0x60,2,0x7f,0x7f,1,0x7f]],
                      funcs:[[0,[],[0x20,0,0x20,1,0x6d]],
                             [0,[],[0x20,0,0x20,1,0x10,0]]],
                      exports:[['div',0,1]]});
                   [D.div(10,3),E(()=>D.div(1,0)),D.div(8,4)].join()"))
    (is-equal "'6.25,Infinity'"
              (js "var F=WB({types:[[0x60,1,0x7c,1,0x7c]],
                      funcs:[[0,[],[0x20,0,0x20,0,0xa2]],
                             [0,[],[0x20,0,0x10,0]]],
                      exports:[['square',0,1]]});
                   [F.square(2.5),1/F.square(-0)].join()"))))

(deftest wasm-small-js-imports
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 0)
        (clairn/js/wasm-compile:*wasm-native-later* nil))
    (js *wb*)
    ;; Forward two externrefs to JS. Force compilation on the first call
    ;; where supported, and run the same checks on the closure backend.
    (js "function forward(h) {
           return WB({types:[[96,2,111,111,1,111]], imports:[[1,109,1,104,0,0]],
                      env:{m:{h}}, funcs:[[0,[],[32,0,32,1,16,0]]],
                      exports:[['f',0,1]]}).f
         }")
    (is-equal "'undefined,7,TypeError,3,2'"
              (js "var read=forward((o,k)=>o===null?void 0:o[k]), hits=0;
                   var obj={get a(){hits++;return read({x:7},'x')}};
                   [String(read(null,'x')),read(obj,'a'),E(()=>read(undefined,'a')),
                    read({get a(){hits++;return 3}},'a'),hits].join()"))
    (is-equal "'1,2,3,4,5,6,7,8,8,2'"
              (js "var calls=0;
                   var classify=forward(x=>{
                     switch(typeof x) {
                       case 'number':return 1; case 'string':return 2;
                       case 'boolean':return 3; case 'function':return 4;
                       case 'symbol':return 5; case 'bigint':return 6;
                       case 'undefined':return 7; default:return slow(x);
                     }
                   });
                   function slow(x){calls++;return 8}
                   [1,'a',true,()=>1,Symbol(),1n,undefined,{},null].map(x=>classify(x)).concat(calls).join()"))
    (is-equal "'false,0,2,9,TypeError,7'"
              (js "var fresh=forward(()=>[]), append=forward((o,v)=>o.push(v));
                   var first=fresh(), second=fresh(); append(first,1);
                   var receiver={n:5,push(v){return this.n+v}};
                   var r=append(receiver,4); receiver.push=0;
                   [first===second,second.length,append(first,2),r,E(()=>append(receiver,3)),
                    append({get push(){return v=>append([1],v)+5}},4)].join()"))
    (is-equal "'8,42,TypeError'"
              (js "var convert=forward(v=>Number(v)), oldNumber=Number;
                   var a=convert('8'); Number=v=>42; var b=convert(1);
                   Number=null; var err=E(()=>convert(2)); Number=oldNumber;
                   [a,b,err].join()"))
    (is-equal "'4,5,6,TypeError,9'"
              (js "var cap=4, inc=forward(x=>x+1);
                   [forward(()=>cap)(),forward((a,b,c)=>c===void 0?5:0)(),
                    forward((a=6)=>a)(),E(()=>forward(class {})()),
                    inc({valueOf(){return inc(7)}})].join()"))))

(deftest wasm-float-imports
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 0)
        (clairn/js/wasm-compile:*wasm-native-later* nil))
    (js *wb*)
    ;; Repeated calls exercise both inlined JS and the ordinary fallback.
    (js "function floatChain(t,h,n) {
           let ops=[32,0]; while(n-->0)ops.push(16,0);
           return WB({types:[[96,1,t,1,t]], imports:[[1,109,1,104,0,0]],
                      env:{m:{h}}, funcs:[[0,[],ops]],exports:[['f',0,1]]}).f
         }")
    (is-equal "'true,true,Infinity,16777216,16777217'"
              (js "var f=floatChain(124,x=>x,12), g=floatChain(125,x=>x,12);
                   [Object.is(f(-0),-0),Number.isNaN(g(NaN)),f(Infinity),
                    g(16777217),f(16777217)].join()"))
    ;; Coercion happens once per return, before rounding to the result type.
    (is-equal "'16777216,4,16777220,8,TypeError'"
              (js "var count=0, box=x=>({valueOf(){count++;return x+1}});
                   var a=floatChain(125,box,4), b=floatChain(124,box,4);
                   [a(16777216),count,b(16777216),count,E(()=>floatChain(124,x=>1n,1)(0))].join()"))))

(deftest wasm-local-reference-tests
  (let ((clairn/js/wasm-compile:*wasm-native-threshold* 0)
        (clairn/js/wasm-compile:*wasm-native-later* nil))
    (js *wb*)
    (js "function checked(ops){
           return WB({types:[[0x5f,0],[0x5f,1,127,0],[0x60,1,110,1,127]],
                      funcs:[[2,[],ops]],exports:[['f',0,0]]}).f
         }
         var get=[32,0], test=[...get,251,20,0], cast=[...get,251,22,0,26];
         var make=WB({types:[[0x5f,0],[0x5f,1,127,0],[96,0,1,110]],
                      funcs:[[2,[],[251,1,0]],[2,[],[251,1,1]]],
                      exports:[['a',0,0],['b',0,1]]});
         var a=make.a(),b=make.b()")
    ;; The successful check applies only inside its arm, with the same
    ;; nullability and until the local changes (including via local.tee).
    (is-equal "'1,0,RuntimeError,RuntimeError,RuntimeError'"
              (js "var same=checked([...test,4,127,...cast,...test,5,65,0,11]);
                   var change=checked([...test,4,64,208,110,34,0,26,...cast,11,65,1]);
                   var after=checked([...test,4,64,...cast,11,...cast,65,1]);
                   var nullable=checked([...get,251,21,0,4,64,...cast,11,65,1]);
                   [same(a),same(b),E(()=>change(a)),E(()=>after(b)),E(()=>nullable(null))].join()"))
    ;; Only the fall-through path of br_on_cast_fail has a proof.
    (is-equal "'1,0,0,1,0'"
              (js "var guarded=checked([2,110,...get,251,25,1,0,110,0,26,
                                        ...get,251,25,1,0,110,0,26,...test,15,11,26,65,0]);
                   var branch=checked([2,64,...test,69,13,0,...cast,65,1,15,11,65,0]);
                   [guarded(a),guarded(b),guarded(null),branch(a),branch(b)].join()"))
    ;; An incoming back edge invalidates the test before the loop.
    (is-equal "'RuntimeError'"
              (js "var back=checked([...test,4,64,3,64,...cast,...get,209,13,1,208,110,33,0,12,0,11,11,65,0]);
                   E(()=>back(a))"))
    ;; A local may match any of several final types. A trap in the
    ;; second operand of i32.or must still occur when the first is true.
    (is-equal "'1,1,0,0,RuntimeError'"
              (js "var union=checked([...test,...get,251,20,1,114]);
                   var trap=checked([...test,...get,251,22,1,251,20,1,114]);
                   [union(a),union(b),union(3),union(null),E(()=>trap(a))].join()"))))
