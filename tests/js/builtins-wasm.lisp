;;;; Tests of the built-ins: WebAssembly.Memory and the ArrayBuffers that
;;;; cannot be transferred.  The expected values were recorded from Chrome.

(in-package :clairn.js.tests)

(deftest wasm-memory
  (is-equal "'ok'"
            (js "function E(f){try{return ''+f()}catch(e){return e.constructor.name}}; 'ok'"))
  (is-equal "'object[object WebAssembly][object WebAssembly.Memory]65536true1'"
            (js "(function(){var m=new WebAssembly.Memory({initial:1});return typeof WebAssembly+Object.prototype.toString.call(WebAssembly)+Object.prototype.toString.call(m)+m.buffer.byteLength+(m.buffer===m.buffer)+WebAssembly.Memory.length})()"))
  (is-equal "'1,2,true,131072,7,2,RangeError,false'"
            (js "(function(){var m=new WebAssembly.Memory({initial:1,maximum:3});var b=m.buffer;new Uint8Array(b)[5]=7;var r=[m.grow(1)];r.push(m.grow(0));r.push(b.detached);r.push(m.buffer.byteLength);r.push(new Uint8Array(m.buffer)[5]);r.push(m.grow(0));r.push(E(function(){return m.grow(2)}));r.push(m.buffer.detached);return r.join()})()"))
  (is-equal "'TypeError,TypeError,false,TypeError,TypeError,RangeError,RangeError,TypeError,TypeError,true'"
            (js "(function(){var m=new WebAssembly.Memory({initial:1});var b=m.buffer;var r=[E(function(){return b.transfer()}),E(function(){return b.transferToFixedLength()}),b.detached];try{structuredClone(b,{transfer:[b]})}catch(e){r.push(e.name)}r.push(E(function(){return WebAssembly.Memory({initial:1})}),E(function(){return new WebAssembly.Memory({initial:65537})}),E(function(){return new WebAssembly.Memory({initial:2,maximum:1})}),E(function(){return new WebAssembly.Memory({})}),E(function(){return new WebAssembly.Memory({initial:-1})}),structuredClone(b).byteLength===65536);return r.join()})()")))
