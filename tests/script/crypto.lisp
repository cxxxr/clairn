;;;; crypto.subtle as scripts see it: CryptoKey, the formats of keys and
;;;; the errors (as Chrome gives them).

(defpackage :clairn-tests/script/crypto
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js #:js-all #:make-test-window))

(in-package :clairn-tests/script/crypto)

(defmacro js-async (window source)
  "The value that the async function body SOURCE gives (or \"!\" and the name
of what it throws), after the event loop ran."
  `(progn
     (js ,window ,(concatenate 'string
                               "globalThis.result = undefined; (async () => { " source " })()"
                               ".then((v) => { result = String(v); }, (e) => { result = '!' + e.name; })"))
     (js ,window "result")))

(deftest subtle-crypto-keys
  (let ((w (make-test-window "<p>")))
    ;; a DPoP proof as jp.mercari.com makes it: ECDSA P-256, the public key as a JWK
    (is-equal "private public sign verify ECDSA P-256 true false crv,ext,key_ops,kty,x,y 43 64 true"
              (js-async w "const S = crypto.subtle;
const k = await S.generateKey({name: 'ECDSA', namedCurve: 'P-256'}, false, ['sign', 'verify']);
const jwk = await S.exportKey('jwk', k.publicKey);
const data = new TextEncoder().encode('header.payload');
const sig = await S.sign({name: 'ECDSA', hash: {name: 'SHA-256'}}, k.privateKey, data);
return [k.privateKey.type, k.publicKey.type, k.privateKey.usages, k.publicKey.usages,
        k.publicKey.algorithm.name, k.publicKey.algorithm.namedCurve, k.publicKey.extractable,
        k.privateKey.extractable, Object.keys(jwk), jwk.x.length, sig.byteLength,
        await S.verify({name: 'ECDSA', hash: 'SHA-256'}, k.publicKey, sig, data)].join(' ');"))
    (is-equal "!InvalidAccessError"
              (js-async w "const k = await crypto.subtle.generateKey({name: 'ECDSA', namedCurve: 'P-256'}, false, ['sign']);
return crypto.subtle.exportKey('jwk', k.privateKey);"))
    (is-equal "!NotSupportedError"
              (js-async w "return crypto.subtle.generateKey({name: 'ECDSA', namedCurve: 'P-255'}, true, ['sign']);"))
    (is-equal "!SyntaxError"
              (js-async w "return crypto.subtle.generateKey({name: 'AES-GCM', length: 128}, true, ['sign']);"))
    (is-equal "!OperationError"
              (js-async w "return crypto.subtle.generateKey({name: 'AES-GCM', length: 192}, true, ['encrypt']);"))
    (is-equal "[object CryptoKey] [object SubtleCrypto] [object Crypto] true"
              (js-async w "const k = await crypto.subtle.generateKey({name: 'HMAC', hash: 'SHA-256'}, true, ['sign']);
return [String(k), String(crypto.subtle), String(crypto), crypto.subtle instanceof SubtleCrypto].join(' ');"))
    ;; digests beyond SHA-256
    (is-equal "48 64 cb00753f"
              (js-async w "const d = async (h) => new Uint8Array(await crypto.subtle.digest(h, new TextEncoder().encode('abc')));
const a = await d('SHA-384'), b = await d('sha-512');
return [a.length, b.length, [...a.slice(0, 4)].map((x) => x.toString(16).padStart(2, '0')).join('')].join(' ');"))))

(deftest subtle-crypto-ciphers-and-derivation
  (let ((w (make-test-window "<p>")))
    (is-equal "hello true OperationError"
              (js-async w "const S = crypto.subtle, iv = new Uint8Array(12);
const k = await S.importKey('raw', new Uint8Array(16), 'AES-GCM', true, ['encrypt', 'decrypt']);
const c = await S.encrypt({name: 'AES-GCM', iv}, k, new TextEncoder().encode('hello'));
const p = new TextDecoder().decode(await S.decrypt({name: 'AES-GCM', iv}, k, c));
const bad = new Uint8Array(c.slice(0)); bad[0] ^= 1;
let e = 'none'; try { await S.decrypt({name: 'AES-GCM', iv}, k, bad); } catch (x) { e = x.name; }
return [p, c.byteLength === 21, e].join(' ');"))
    ;; RFC 6070: PBKDF2-HMAC-SHA1, 2 iterations
    (is-equal "ea6c014dc72d6f8ccd1ed92ace1d41f0d8de8957"
              (js-async w "const S = crypto.subtle, t = new TextEncoder();
const k = await S.importKey('raw', t.encode('password'), 'PBKDF2', false, ['deriveBits']);
const b = await S.deriveBits({name: 'PBKDF2', hash: 'SHA-1', salt: t.encode('salt'), iterations: 2}, k, 160);
return [...new Uint8Array(b)].map((x) => x.toString(16).padStart(2, '0')).join('');"))
    (is-equal "true 32"
              (js-async w "const S = crypto.subtle;
const a = await S.generateKey({name: 'ECDH', namedCurve: 'P-256'}, true, ['deriveBits']);
const b = await S.generateKey({name: 'ECDH', namedCurve: 'P-256'}, true, ['deriveBits']);
const x = new Uint8Array(await S.deriveBits({name: 'ECDH', public: b.publicKey}, a.privateKey, 256));
const y = new Uint8Array(await S.deriveBits({name: 'ECDH', public: a.publicKey}, b.privateKey, 256));
return [x.every((v, i) => v === y[i]), x.length].join(' ');"))
    ;; the formats of keys go and come back
    (is-equal "true true 91 138"
              (js-async w "const S = crypto.subtle, alg = {name: 'ECDSA', namedCurve: 'P-256'};
const k = await S.generateKey(alg, true, ['sign', 'verify']);
const spki = await S.exportKey('spki', k.publicKey), pkcs8 = await S.exportKey('pkcs8', k.privateKey);
const pub = await S.importKey('spki', spki, alg, true, ['verify']);
const priv = await S.importKey('jwk', await S.exportKey('jwk', k.privateKey), alg, true, ['sign']);
const raw = await S.importKey('raw', await S.exportKey('raw', k.publicKey), alg, true, ['verify']);
const data = new Uint8Array([1, 2, 3]), sig = await S.sign({name: 'ECDSA', hash: 'SHA-256'}, priv, data);
return [await S.verify({name: 'ECDSA', hash: 'SHA-256'}, pub, sig, data),
        await S.verify({name: 'ECDSA', hash: 'SHA-256'}, raw, sig, data), spki.byteLength, pkcs8.byteLength].join(' ');"))))

(deftest crypto-random
  (js-all "<p>"
    "const a = crypto.getRandomValues(new Uint8Array(32)), b = crypto.getRandomValues(new Uint8Array(32));
a.some((v, i) => v !== b[i])" "true"
    "/^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/.test(crypto.randomUUID())" "true"
    "try { crypto.getRandomValues(new Float64Array(2)) } catch (e) { e.name }" "TypeMismatchError"
    "try { crypto.getRandomValues(new Uint8Array(65537)) } catch (e) { e.name }" "QuotaExceededError"))

(deftest structured-clone-crypto-key
  (let ((w (make-test-window "<p>")))
    ;; a key that structuredClone (and so IndexedDB and postMessage) copies still works
    (is-equal "true secret HMAC SHA-256 sign,verify false true true true"
              (js-async w "const S = crypto.subtle;
const k = await S.generateKey({name: 'HMAC', hash: 'SHA-256'}, false, ['sign', 'verify']);
const c = structuredClone(k);
const data = new TextEncoder().encode('message');
const sig = await S.sign('HMAC', k, data);
return [c instanceof CryptoKey, c.type, c.algorithm.name, c.algorithm.hash.name, c.usages,
        c.extractable, await S.verify('HMAC', c, sig, data), c !== k,
        c.algorithm !== k.algorithm].join(' ');"))
    ;; a key pair, and the same key twice in one graph
    (is-equal "true true private public true"
              (js-async w "const k = await crypto.subtle.generateKey({name: 'ECDSA', namedCurve: 'P-256'}, false, ['sign', 'verify']);
const c = structuredClone({keys: [k.privateKey, k.publicKey, k.privateKey]});
const data = new TextEncoder().encode('x');
const sig = await crypto.subtle.sign({name: 'ECDSA', hash: 'SHA-256'}, c.keys[0], data);
return [c.keys[0] === c.keys[2], c.keys[1] instanceof CryptoKey, c.keys[0].type, c.keys[1].type,
        await crypto.subtle.verify({name: 'ECDSA', hash: 'SHA-256'}, k.publicKey, sig, data)].join(' ');"))
    ;; Blob, File and FileList are serializable too
    (is-equal "true text/plain abc true a.txt 5 abc true 0"
              (js-async w "const b = structuredClone(new Blob(['abc'], {type: 'text/plain'}));
const f = structuredClone(new File(['abc'], 'a.txt', {lastModified: 5}));
const l = structuredClone(Object.create(FileList.prototype));
return [b instanceof Blob, b.type, await b.text(), f instanceof File, f.name, f.lastModified,
        await f.text(), l instanceof FileList, l.length].join(' ');"))
    ;; an instance of a class of the page stays an ordinary object
    (is-equal "false 1"
              (js w "class A { constructor() { this.x = 1; } } const a = structuredClone(new A()); [a instanceof A, a.x].join(' ')"))))
