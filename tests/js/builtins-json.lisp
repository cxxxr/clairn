;;;; Tests of the built-ins: JSON.

(defpackage :clairn-tests/js/builtins-json
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/engine #:*test-realm*)
  (:import-from :clairn-tests/js/unicode #:js)
  (:import-from :clairn/js/realm)
  (:export #:def-jdi-test))

(in-package :clairn-tests/js/builtins-json)

;;; The tests of JSON, Date and Intl run their scripts in a realm of their
;;; own (shared by the three files), so that their global variables do not
;;; meet those of the other test files.
(defvar *jdi-test-realm* nil)

(defmacro def-jdi-test (name &body body)
  `(deftest ,name
     (let ((*test-realm* (or *jdi-test-realm*
                             (setf *jdi-test-realm* (clairn/js/realm::make-realm)))))
       ,@body)))

(def-jdi-test json-parse-values
  (is-equal "'{\"a\":[1,2.5,-0.5,1000,\"x\\né\",true,false,null,{}],\"b\":{\"c\":{}}}'"
            (js "JSON.stringify(JSON.parse('{\"a\":[1,2.5,-0.5,1e3,\"x\\\\n\\\\u00e9\",true,false,null,{}],\"b\":{\"c\":{}}}'))"))
  (is-equal "'number string boolean object object'"
            (js "typeof JSON.parse('1') + ' ' + typeof JSON.parse('\"a\"') + ' ' + typeof JSON.parse('true') + ' ' + typeof JSON.parse('null') + ' ' + typeof JSON.parse('[]')"))
  (is-equal "-Infinity" (js "1 / JSON.parse('-0')"))
  (is-equal "true" (js "JSON.parse('-0.0e5') === 0 && 1 / JSON.parse('-0.0e5') < 0"))
  (is-equal "'123456789012 1e+21 1.5e-7 0.1 -12345678 Infinity'"
            (js "JSON.parse('123456789012') + ' ' + JSON.parse('1E21') + ' ' + JSON.parse('15e-8') + ' ' + JSON.parse('0.1') + ' ' + JSON.parse('-12345678') + ' ' + JSON.parse('1e999')"))
  (is-equal "true" (js "JSON.parse('0.30000000000000004') === 0.1 + 0.2 && JSON.parse('9007199254740993') === 9007199254740992"))
  (is-equal "'ok'" (js "JSON.parse(' \\t\\n\\r \"ok\" \\n')"))
  (is-equal "3" (js "JSON.parse('\"\\\\ud83d\\\\ude00x\"').length"))
  (is-equal "'34,92,47,8,12,10,13,9'"
            (js "var esc = JSON.parse('\"\\\\\"\\\\\\\\\\\\/\\\\b\\\\f\\\\n\\\\r\\\\t\"'), codes = []; for (var i = 0; i < esc.length; i++) codes.push(esc.charCodeAt(i)); String(codes)"))
  ;; text that is not a string is converted
  (is-equal "[ 1, 2 ]" (js "JSON.parse({toString(){ return '[1,2]' }})"))
  (is-equal "null" (js "JSON.parse(null)")))

(def-jdi-test json-parse-objects
  ;; duplicate keys: the last wins; __proto__ is an ordinary property
  (is-equal "'{\"1\":2,\"a\":3,\"b\":1}'" (js "JSON.stringify(JSON.parse('{\"a\":1,\"b\":1,\"a\":3,\"1\":2}'))"))
  (is-equal "'true true 1'"
            (js "var o = JSON.parse('{\"__proto__\": 1, \"x\": 2}'); Object.prototype.hasOwnProperty.call(o, '__proto__') + ' ' + (Object.getPrototypeOf(o) === Object.prototype) + ' ' + o['__proto__']"))
  (is-equal "'{\"__proto__\":{\"y\":1}}'" (js "JSON.stringify(JSON.parse('{\"__proto__\":{\"y\":1}}'))"))
  ;; records with the same keys, records with other keys, keys with escapes
  (is-equal "'[{\"x\":1,\"y\":\"a\"},{\"x\":2,\"y\":\"b\"},{\"y\":2,\"x\":\"b\"},{\"x\":3},{\"x\":4,\"y\":5,\"z\":6},{\"x\\\\\":1},{\"x\\\"\":2}]'"
            (js "JSON.stringify(JSON.parse('[{\"x\":1,\"y\":\"a\"},{\"x\":2,\"y\":\"b\"},{\"y\":2,\"x\":\"b\"},{\"x\":3},{\"x\":4,\"y\":5,\"z\":6},{\"x\\\\\\\\\":1},{\"x\\\\\"\":2}]'))"))
  (is-equal "'[{\"a\\nb\":1},{\"a\\nb\":2}]'" (js "JSON.stringify(JSON.parse('[{\"a\\\\nb\":1},{\"a\\\\nb\":2}]'))"))
  ;; an object with many keys becomes a dictionary
  (is-equal "'200 199'"
            (js "var s = '{'; for (var i = 0; i < 200; i++) s += (i ? ',' : '') + '\"k' + i + '\":' + i; s += '}'; var big = JSON.parse(s); var n = 0; for (var k in big) n++; n + ' ' + big.k199"))
  (is-equal "'[[],{},[[]],{\"a\":[]}]'" (js "JSON.stringify(JSON.parse(' [ [ ] , { } , [ [ ] ] , { \"a\" : [ ] } ] '))")))

(def-jdi-test json-parse-errors
  (is-equal "THROW SyntaxError: Unexpected token } in JSON at position 5" (js "JSON.parse('{\"a\":}')"))
  (is-equal "THROW SyntaxError: Unexpected end of JSON input" (js "JSON.parse('[1,2')"))
  (is-equal "THROW SyntaxError: Unexpected end of JSON input" (js "JSON.parse('')"))
  (is-equal "THROW SyntaxError: Unexpected number in JSON at position 1" (js "JSON.parse('01')"))
  (is-equal "THROW SyntaxError: Unexpected token x in JSON at position 10" (js "JSON.parse(' [1 , 2 ] x')"))
  (is-equal "THROW SyntaxError: Bad control character in string literal in JSON at position 2"
            (js "JSON.parse('\"a\\nb\"')"))
  (is-equal "THROW SyntaxError: Unexpected token u in JSON at position 0" (js "JSON.parse(undefined)"))
  (is-equal "'SSSSSSSSSSSSSSSSSSSS'"
            (js "var bad = ['{', '[1,]', '{\"a\":1,}', '{a:1}', \"{'a':1}\", '1.', '.5', '+1', '1e', '-', 'tru', 'nul', '\"abc', '\"\\\\x41\"', '\"\\\\u12\"', '[1 2]', '{\"a\" 1}', 'NaN', '0x10', '\"a\"\"b\"'], out = ''; for (var i = 0; i < bad.length; i++) { try { JSON.parse(bad[i]); out += '-' } catch (e) { out += e instanceof SyntaxError ? 'S' : '?' } } out"))
  ;; nesting is bounded by memory only when parsing; stringify and the reviver throw
  (is-equal "'20000 RangeError RangeError'"
            (js "var deep = ''; for (var i = 0; i < 20000; i++) deep += '['; for (var i = 0; i < 20000; i++) deep += ']'; var v = JSON.parse(deep), n = 0; for (var p = v; p.length; p = p[0]) n++; var r1, r2; try { JSON.stringify(v) } catch (e) { r1 = e.name } try { JSON.parse(deep, function (k, x) { return x }) } catch (e) { r2 = e.name } (n + 1) + ' ' + r1 + ' ' + r2")))

(def-jdi-test json-parse-reviver
  (is-equal "'[{\"x\":2,\"y\":\"a\"},{\"x\":4}]'"
            (js "JSON.stringify(JSON.parse('[{\"x\":1,\"y\":\"a\"},{\"x\":2,\"y\":null}]', function (k, v) { return typeof v === 'number' ? v * 2 : v === null ? undefined : v }))"))
  (is-equal "'a,b,0,1,c,d,,'"
            (js "var order = ''; JSON.parse('{\"a\":1,\"b\":2,\"c\":[3,4],\"d\":{}}', function (k, v) { order += k + ','; return v }); order"))
  (is-equal "'true'" (js "var holder; JSON.parse('5', function (k, v) { holder = this; return v }); String(holder[''] === 5 && Object.getPrototypeOf(holder) === Object.prototype)"))
  (is-equal "'[1,null,3]'" (js "JSON.stringify(JSON.parse('[1,2,3]', function (k, v) { return k === '1' ? undefined : v }))")))

(def-jdi-test json-stringify-values
  (is-equal "'{\"a\":1,\"b\":[1,2,{\"e\":\"x\"}],\"f\":false}'"
            (js "JSON.stringify({a:1,b:[1,2,{c:undefined,d:function(){},e:'x'}],f:false})"))
  (is-equal "'[null,null,null,null,null]'" (js "JSON.stringify([undefined, function(){}, NaN, Infinity, -Infinity])"))
  (is-equal "'undefined undefined 5 \"5\" true null'"
            (js "JSON.stringify(undefined) + ' ' + JSON.stringify(function(){}) + ' ' + JSON.stringify(new Number(5)) + ' ' + JSON.stringify(new String(5)) + ' ' + JSON.stringify(new Boolean(true)) + ' ' + JSON.stringify(null)"))
  (is-equal "'0 1e+21 123456789012 -5.5 0.1 1e-7 536870912 -536870912'"
            (js "JSON.stringify(-0) + ' ' + JSON.stringify(1e21) + ' ' + JSON.stringify(123456789012) + ' ' + JSON.stringify(-5.5) + ' ' + JSON.stringify(0.1) + ' ' + JSON.stringify(1e-7) + ' ' + JSON.stringify(536870912) + ' ' + JSON.stringify(-536870912)"))
  (is-equal "'\"\\ud800\\\"\\\\\\n\\u0001\\u001f\\b\\f\\r\\t é😀\\udc00\"'"
            (js "JSON.stringify('\\ud800\"\\\\\\n\\u0001\\u001f\\b\\f\\r\\t é😀\\udc00')") )
  (is-equal "'{\"1\":1,\"b\":2,\"a\":3}'" (js "JSON.stringify({b:2, a:3, 1:1})"))
  (is-equal "'{\"a\":5}'" (js "var acc = {}; Object.defineProperty(acc, 'a', {get(){ return 5 }, enumerable: true}); Object.defineProperty(acc, 'h', {value: 1, enumerable: false}); JSON.stringify(acc)"))
  (is-equal "'[1,null,3] 3'" (js "var sparse = [1,,3]; JSON.stringify(sparse) + ' ' + sparse.length"))
  (is-equal "THROW TypeError: Do not know how to serialize a BigInt" (js "JSON.stringify({a:1n})"))
  (is-equal "THROW TypeError: Converting circular structure to JSON" (js "var cyc = []; cyc[0] = {a: cyc}; JSON.stringify(cyc)"))
  (is-equal "'[{},{}]'" (js "var shared = {}; JSON.stringify([shared, shared])")))

(def-jdi-test json-stringify-to-json
  (is-equal "'5 \"k:a\" {\"d\":\"x\"}'"
            (js "JSON.stringify({toJSON(){ return 5 }}) + ' ' + JSON.stringify({a: {toJSON(k){ return 'k:' + k }}}).slice(5, 10) + ' ' + JSON.stringify({d: {toJSON(){ return 'x' }}})"))
  ;; a toJSON that appears on a prototype later is seen
  (is-equal "'{\"p\":1} \"proto\" {\"p\":1} {\"0\":7,\"length\":1,\"toJSON\":null}'"
            (js "var plain = {p: 1}; var r1 = JSON.stringify(plain); Object.prototype.toJSON = function(){ return 'proto' }; var r2 = JSON.stringify(plain); delete Object.prototype.toJSON; var r3 = JSON.stringify(plain); Array.prototype.toJSON = function(){ return {length: 1, 0: 7, toJSON: null} }; var r4 = JSON.stringify([1,2]); delete Array.prototype.toJSON; r1 + ' ' + r2 + ' ' + r3 + ' ' + r4"))
  (is-equal "'\"1n\"'" (js "BigInt.prototype.toJSON = function(){ return this.toString() + 'n' }; var rb = JSON.stringify(1n); delete BigInt.prototype.toJSON; rb"))
  ;; a property removed while its sibling is serialized
  (is-equal "'{\"a\":\"x\"}'" (js "var mut = {a: {toJSON(){ delete mut.b; return 'x' }}, b: 1}; JSON.stringify(mut)")))

(def-jdi-test json-stringify-replacer-and-space
  (is-equal "'{\"a\":1,\"c\":{\"a\":5}}'" (js "JSON.stringify({b:2,a:1,c:{a:5,z:1}}, ['a','c','a'])"))
  (is-equal "'{\"1\":\"x\",\"b\":2}'" (js "JSON.stringify({1:'x', b:2, c:3}, [1, new String('b'), {}, true])"))
  (is-equal "'{\"b\":2}'" (js "JSON.stringify({a:1,b:2}, function (k, v) { return k === 'a' ? undefined : v })"))
  (is-equal "',a,b,0,1'" (js "var keys = []; JSON.stringify({a:1,b:[5,6]}, function (k, v) { keys.push(k); return v }); String(keys)"))
  (is-equal "'{
  \"a\": [],
  \"b\": {},
  \"c\": [
    1,
    {
      \"d\": null
    }
  ]
}'" (js "JSON.stringify({a:[],b:{},c:[1,{d:null}]}, null, 2)"))
  (is-equal "'{
--\"a\": 1
}'" (js "JSON.stringify({a:1}, null, '--')"))
  (is-equal "true" (js "JSON.stringify([1], null, 100) === '[\\n          1\\n]'"))
  (is-equal "true" (js "JSON.stringify([1], null, '0123456789abc') === '[\\n01234567891\\n]'"))
  (is-equal "'[1] [1] [1]'" (js "JSON.stringify([1], null, 0) + ' ' + JSON.stringify([1], null, '') + ' ' + JSON.stringify([1], null, true)")))

(def-jdi-test json-object-itself
  (is-equal "'[object JSON] 2 3 parse stringify'"
            (js "Object.prototype.toString.call(JSON) + ' ' + JSON.parse.length + ' ' + JSON.stringify.length + ' ' + JSON.parse.name + ' ' + JSON.stringify.name"))
  (is-equal "THROW TypeError: JSON is not a constructor" (js "new JSON()"))
  (is-equal "'{\"big\":12345678901234567890} true false'"
            (js "var raw = JSON.rawJSON('12345678901234567890'); JSON.stringify({big: raw}) + ' ' + JSON.isRawJSON(raw) + ' ' + JSON.isRawJSON({})")))

(def-jdi-test json-round-trip
  ;; a generated document survives parse and stringify unchanged
  (is-equal "'true true 30'"
            (js "var doc = {items: []}; for (var i = 0; i < 30; i++) doc.items.push({id: i, name: 'n\\u3042\"' + i, ok: i % 2 === 0, score: i / 7, tags: ['a', 'b' + i], pos: {lat: -i * 1.5, alt: null}, meta: i % 3 ? {} : {['k' + i]: i}}); var text = JSON.stringify(doc); var again = JSON.stringify(JSON.parse(text)); var pretty = JSON.stringify(JSON.parse(JSON.stringify(doc, null, '\\t'))); (text === again) + ' ' + (pretty === text) + ' ' + JSON.parse(text).items.length")))
