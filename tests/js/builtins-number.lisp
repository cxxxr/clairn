;;;; Tests of the built-ins: Number, BigInt, the global functions on numbers and URIs.
;;;; The expected values are those of Node.js (V8).

(defpackage :clairn-tests/js/builtins-number
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-number)

(deftest builtins-number-constructor
  (is-equal "'31,12,10,0,0,5,NaN,0,1000,3,NaN,1,7'"
            (js "'' + Number('0x1f') + ',' + Number(' 12 ') + ',' + Number(10n) + ',' + Number() + ',' + Number(null) + ',' + new Number(5) + ',' + Number(undefined) + ',' + Number('') + ',' + Number('1e3') + ',' + Number('0b11') + ',' + Number('12px') + ',' + Number(true) + ',' + Number({valueOf(){return 7}})"))
  (is-equal "'1.1805916207174113e+21,-Infinity,9007199254740992,-5,Infinity'"
            (js "Number(2n**70n) + ',' + Number(-(2n**1100n)) + ',' + Number(9007199254740993n) + ',' + Number(-5n) + ',' + (1/Number(0n))"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Number(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'numberobject1Numbertrue0[object Number]'"
            (js "typeof Number('1') + typeof new Number(1) + Number.length + Number.name + (Number.prototype.constructor === Number) + Number.prototype.valueOf() + Object.prototype.toString.call(Number.prototype)"))
  (is-equal "'42,true,41.0'"
            (js "(function(){ class N extends Number { f() { return this + 1 } } var n = new N(41); return n.f() + ',' + (n instanceof Number) + ',' + n.toFixed(1) })()"))
  (is-equal "'2.220446049250313e-16,9007199254740991,1.7976931348623157e+308,-9007199254740991,5e-324,NaN,-Infinity,Infinity'"
            (js "'' + Number.EPSILON + ',' + Number.MAX_SAFE_INTEGER + ',' + Number.MAX_VALUE + ',' + Number.MIN_SAFE_INTEGER + ',' + Number.MIN_VALUE + ',' + Number.NaN + ',' + Number.NEGATIVE_INFINITY + ',' + Number.POSITIVE_INFINITY"))
  (is-equal "'falsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse falsefalsefalse '"
            (js "(function(){ var names = ['EPSILON','MAX_SAFE_INTEGER','MAX_VALUE','MIN_SAFE_INTEGER','MIN_VALUE','NaN','NEGATIVE_INFINITY','POSITIVE_INFINITY','prototype'], s = ''; for (var i = 0; i < names.length; i++) { var d = Object.getOwnPropertyDescriptor(Number, names[i]); s += '' + d.writable + d.enumerable + d.configurable + ' ' } return s })()"))
  (is-equal "'Infinity0truetruetrue'"
            (js "'' + (Number.MAX_VALUE * 2) + (Number.MIN_VALUE / 2) + (Number.EPSILON === 2**-52) + (1 + Number.EPSILON > 1) + (1 + Number.EPSILON / 2 === 1)")))

(deftest builtins-number-predicates
  (is-equal "'falsefalsetruefalsetrue,truefalsetruefalsefalsetruetrue,truefalsefalse,falsetruetruefalsefalsetrue'"
            (js "'' + Number.isFinite(1/0) + Number.isFinite('1') + Number.isFinite(1) + Number.isFinite(NaN) + Number.isFinite(1.5) + ',' + Number.isInteger(5.0) + Number.isInteger(5.5) + Number.isInteger(1e300) + Number.isInteger('5') + Number.isInteger(1/0) + Number.isInteger(-0) + Number.isInteger(4503599627370496.5) + ',' + Number.isNaN(NaN) + Number.isNaN('x') + Number.isNaN(1) + ',' + Number.isSafeInteger(2**53) + Number.isSafeInteger(2**53-1) + Number.isSafeInteger(-(2**53-1)) + Number.isSafeInteger(1.5) + Number.isSafeInteger('1') + Number.isSafeInteger(3)"))
  (is-equal "'truefalsetruefalsefalsetruefalsefalsetrue'"
            (js "'' + isNaN('x') + isNaN('1') + isNaN() + isNaN(null) + isFinite('1e400') + isFinite('12') + isFinite() + isFinite(-1/0) + isFinite(null)"))
  (is-equal "'TypeError'"
            (js "(function(){ try { isNaN(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { isFinite(1n); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'1121truetrueparseIntparseFloat'"
            (js "'' + isNaN.length + isFinite.length + parseInt.length + parseFloat.length + (Number.parseInt === parseInt) + (Number.parseFloat === parseFloat) + parseInt.name + parseFloat.name")))

(deftest builtins-number-parse
  (is-equal "'31,12,35,0,-Infinity,1,NaN,3,NaN,1,5,NaN,123,-42,31,0,NaN,3,1.2345678901234568e+29,255,15,-7,7'"
            (js "'' + parseInt('0x1f') + ',' + parseInt('12px') + ',' + parseInt('z', 36) + ',' + parseInt('-0') + ',' + 1/parseInt('-0') + ',' + parseInt('1e3') + ',' + parseInt('') + ',' + parseInt('11', 2) + ',' + parseInt('9', 37) + ',' + parseInt(1e21) + ',' + parseInt(0.0000005) + ',' + parseInt(null) + ',' + parseInt('123', 0) + ',' + parseInt('  \\n-42') + ',' + parseInt('0X1F', 16) + ',' + parseInt('0x1F', 10) + ',' + parseInt('11', 1) + ',' + parseInt('11', 4294967298) + ',' + parseInt('123456789012345678901234567890') + ',' + parseInt('ff', 16.9) + ',' + parseInt(15.99) + ',' + parseInt(-7) + ',' + parseInt('7', '8')"))
  (is-equal "'3.14,0.5,-Infinity,1e-7,NaN,-Infinity,1500,1,0,1,NaN,1e+21'"
            (js "'' + parseFloat('3.14abc') + ',' + parseFloat('.5') + ',' + parseFloat('-Infinityx') + ',' + parseFloat('1e-7') + ',' + parseFloat('x') + ',' + 1/parseFloat('-0') + ',' + parseFloat('  +1.5e3x') + ',' + parseFloat('1e') + ',' + parseFloat('0x10') + ',' + parseFloat('1_0') + ',' + parseFloat('infinity') + ',' + parseFloat(1e21)"))
  (is-equal "'TypeError'"
            (js "(function(){ try { parseInt(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { parseFloat(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'sr'"
            (js "(function(){ var log = ''; parseInt({toString(){ log += 's'; return '10' }}, {valueOf(){ log += 'r'; return 2 }}); return log })()")))

(deftest builtins-number-to-string
  (is-equal "'ff,0.1,-73.i,NaN,0.1,255,255,1e+21,0,1e-7,10000000000000000000000000000000,-Infinity,ff,11111111,12'"
            (js "'' + (255).toString(16) + ',' + (0.5).toString(2) + ',' + (-255.5).toString(36) + ',' + NaN.toString(2) + ',' + (1/3).toString(3) + ',' + (255).toString() + ',' + (255).toString(undefined) + ',' + (1e21).toString() + ',' + (-0).toString() + ',' + (1e-7).toString(10) + ',' + (2**31).toString(2) + ',' + (-Infinity).toString(36) + ',' + (255).toString('16') + ',' + (255).toString(2.9) + ',' + new Number(10).toString(8)"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toString(1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toString(37); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toString(Infinity); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toString(null); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Number.prototype.toString.call('1'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Number.prototype.valueOf.call({}); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Number.prototype.toFixed.call(true, 1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'1.00,1e+21,0.00,-2,123.4560000000,0.0000010,NaN,3,0.0,1.4,1000000000000000128,1,2,-0.00,123.46,102,Infinity'"
            (js "'' + (1.005).toFixed(2) + ',' + (1e21).toFixed(2) + ',' + (0).toFixed(2) + ',' + (-1.5).toFixed(0) + ',' + (123.456).toFixed(10) + ',' + (0.000001).toFixed(7) + ',' + NaN.toFixed(2) + ',' + (2.5).toFixed() + ',' + (-0).toFixed(1) + ',' + (1.45).toFixed(1) + ',' + (1000000000000000128).toFixed(0) + ',' + (0.5).toFixed(0) + ',' + (1.5).toFixed(0) + ',' + (-1e-10).toFixed(2) + ',' + (123.456).toFixed('2') + ',' + (5e-324).toFixed(100).length + ',' + Infinity.toFixed(5)"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toFixed(101); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toFixed(-1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { NaN.toFixed(Infinity); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'1.23e+5,0e+0,1.5e-7,3e+2,-1.10000000000000008882e+0,Infinity,0.000e+0,1.23456e+5,1.3e+0,1.4e+0,5e-324,NaN,1.0e+2,0.0e+0'"
            (js "'' + (123456).toExponential(2) + ',' + (0).toExponential() + ',' + (1.5e-7).toExponential() + ',' + (255).toExponential(0) + ',' + (-1.1).toExponential(20) + ',' + Infinity.toExponential(1000) + ',' + (0).toExponential(3) + ',' + (123456).toExponential() + ',' + (1.25).toExponential(1) + ',' + (1.35).toExponential(1) + ',' + (5e-324).toExponential() + ',' + NaN.toExponential(-5) + ',' + (99.99).toExponential(1) + ',' + (-0).toExponential(1)"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toExponential(101); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toExponential(-1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toExponential(Infinity); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'123.5,0.00001,1.00e+21,1.2e+5,0.0000,NaN,15,0.0000012,1.2e-7,100,1.3,-2,1000000000000000000000,Infinity'"
            (js "'' + (123.456).toPrecision(4) + ',' + (0.00001).toPrecision(1) + ',' + (1e21).toPrecision(3) + ',' + (123456).toPrecision(2) + ',' + (0).toPrecision(5) + ',' + NaN.toPrecision(1000) + ',' + (15).toPrecision() + ',' + (0.000001234).toPrecision(2) + ',' + (0.0000001234).toPrecision(2) + ',' + (99.99).toPrecision(3) + ',' + (1.25).toPrecision(2) + ',' + (-1.5).toPrecision(1) + ',' + (1e21).toPrecision(22) + ',' + Infinity.toPrecision(0)"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toPrecision(0); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1).toPrecision(101); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'vvRangeErrorNaNvvRangeErrorw'"
            (js "(function(){ var log = ''; try { NaN.toPrecision({valueOf(){ log += 'v'; return 0 }}) } catch (e) { log += e.name } try { (1).toExponential({valueOf(){ log += 'v'; return -1 }}) } catch (e) { log += e.name } return log + NaN.toExponential({valueOf(){ log += 'w'; return -1 }}) + log })()"))
  (is-equal "'1,234.5 1,234,567.891 0 -0 1.001 0.123 1,000,000 1,000,000,000,000,000,000,000 12,345,678,901,234,566,000,000,000 NaN -0 123 -1,234.568 0.001 0.002 0 2.5 536,870,912 -1,000 1,000'"
            (js "'' + (1234.5).toLocaleString() + ' ' + (1234567.891).toLocaleString() + ' ' + (0).toLocaleString() + ' ' + (-0).toLocaleString() + ' ' + (1.0005).toLocaleString() + ' ' + (0.1234567).toLocaleString() + ' ' + (999999.9999).toLocaleString() + ' ' + (1e21).toLocaleString() + ' ' + (1.2345678901234567e25).toLocaleString() + ' ' + NaN.toLocaleString() + ' ' + (-0.0001).toLocaleString() + ' ' + (123).toLocaleString() + ' ' + (-1234.5678).toLocaleString() + ' ' + (0.0005).toLocaleString() + ' ' + (0.0015).toLocaleString() + ' ' + (5e-324).toLocaleString() + ' ' + (2.5).toLocaleString() + ' ' + (536870912).toLocaleString() + ' ' + (-1000).toLocaleString() + ' ' + (999.9995).toLocaleString()"))
  (is-equal "'-%u221E%u221E'"
            (js "escape((-Infinity).toLocaleString() + (1/0).toLocaleString())")))

(deftest builtins-bigint
  (is-equal "'10,16,12,1,0,0,1000000000000000000000,9007199254740992,-5,5,15,5,3,309,0,0'"
            (js "'' + BigInt(10) + ',' + BigInt('0x10') + ',' + BigInt('  12  ') + ',' + BigInt(true) + ',' + BigInt('') + ',' + BigInt(-0) + ',' + BigInt(1e21) + ',' + BigInt(2**53) + ',' + BigInt('-5') + ',' + BigInt('0b101') + ',' + BigInt('0o17') + ',' + BigInt(5n) + ',' + BigInt({valueOf(){return 3}}) + ',' + BigInt(Number.MAX_VALUE).toString().length + ',' + BigInt(false) + ',' + BigInt('  ')"))
  (is-equal "'RangeError'"
            (js "(function(){ try { BigInt(1.5); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'SyntaxError'"
            (js "(function(){ try { BigInt('1.5'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'SyntaxError'"
            (js "(function(){ try { BigInt('1n'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'SyntaxError'"
            (js "(function(){ try { BigInt('-0x10'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'SyntaxError'"
            (js "(function(){ try { BigInt('1e3'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt(undefined); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt(null); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt(); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { BigInt(NaN); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { BigInt(Infinity); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { new BigInt(1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'bigint1BigIntobject13[object BigInt]BigInttrue'"
            (js "'' + typeof BigInt(1) + BigInt.length + BigInt.name + typeof Object(1n) + Object(1n).toString() + (Object(2n) + 1n) + Object.prototype.toString.call(1n) + BigInt.prototype[Symbol.toStringTag] + (BigInt.prototype.constructor === BigInt)"))
  (is-equal "'-1,-128,127,-1,0,3,-5,-1,-9223372036854775808,-9223372036854775808,9223372036854775807,-7,1,1,0,-2,-1'"
            (js "'' + BigInt.asIntN(8, 255n) + ',' + BigInt.asIntN(8, 128n) + ',' + BigInt.asIntN(8, 127n) + ',' + BigInt.asIntN(64, 2n**64n-1n) + ',' + BigInt.asIntN(0, 5n) + ',' + BigInt.asIntN(3, -5n) + ',' + BigInt.asIntN(200, -5n) + ',' + BigInt.asIntN(1, 1n) + ',' + BigInt.asIntN(64, -(2n**63n)) + ',' + BigInt.asIntN(64, 2n**63n) + ',' + BigInt.asIntN(64, -(2n**63n) - 1n) + ',' + BigInt.asIntN(2**53-1, -7n) + ',' + BigInt.asIntN(5, '33') + ',' + BigInt.asIntN('8', true) + ',' + BigInt.asIntN(1, 0n) + ',' + BigInt.asIntN(2, 2n) + ',' + BigInt.asIntN(3.9, 7n)"))
  (is-equal "'1,255,18446744073709551615,0,5,633825300114114700748351602688,0,1,0,3'"
            (js "'' + BigInt.asUintN(8, 257n) + ',' + BigInt.asUintN(8, -1n) + ',' + BigInt.asUintN(64, -1n) + ',' + BigInt.asUintN(0, 5n) + ',' + BigInt.asUintN(2**53-1, 5n) + ',' + BigInt.asUintN(100, 2n**99n) + ',' + BigInt.asUintN(64, 2n**64n) + ',' + BigInt.asUintN(1, -1n) + ',' + BigInt.asUintN(undefined, 7n) + ',' + BigInt.asUintN(3, -(2n**70n) + 3n)"))
  (is-equal "'RangeError'"
            (js "(function(){ try { BigInt.asUintN(-1, 0n); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt.asUintN(1, 1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { BigInt.asIntN(2**53, 0n); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt.asIntN(1, undefined); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'SyntaxError'"
            (js "(function(){ try { BigInt.asUintN(1, 'x'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'bnRangeError22'"
            (js "(function(){ var log = ''; try { BigInt.asIntN({valueOf(){ log += 'b'; return 1 }}, {valueOf(){ log += 'n'; throw new RangeError('x') }}) } catch (e) { log += e.name } return log + BigInt.asIntN.length + BigInt.asUintN.length })()"))
  (is-equal "'ff,-11111111,1000000000000000000000000000000,123,1,234,567,-1,234,5,0,z,-10000000000000000,10,7,bigint,0,123'"
            (js "'' + (255n).toString(16) + ',' + (-255n).toString(2) + ',' + (10n**30n).toString() + ',' + (123n).valueOf() + ',' + (1234567n).toLocaleString() + ',' + (-1234n).toLocaleString() + ',' + (5n).toString(36) + ',' + (0n).toString(2) + ',' + (35n).toString(36) + ',' + (-(2n**64n)).toString(16) + ',' + (10n).toString(undefined) + ',' + BigInt.prototype.toString.call(Object(7n)) + ',' + typeof BigInt.prototype.valueOf.call(Object(7n)) + ',' + BigInt.prototype.toString.length + ',' + (123n).toLocaleString()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1n).toString(1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'RangeError'"
            (js "(function(){ try { (1n).toString(37); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt.prototype.toString.call(1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt.prototype.valueOf.call('1'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { BigInt.prototype.valueOf.call(1); return 'no error' } catch (e) { return e.name } })()")))

(deftest builtins-uri-encode
  (is-equal "'http://a.b/c%20d?e=f&g=h#i http%3A%2F%2Fa.b%2Fc%20d%3Fe%3Df%26g%3Dh%23i %C3%A9%E4%B8%AD%F0%9F%98%80-_.!~*'() ;/?:@&=+$,# %3B%2F%3F%3A%40%26%3D%2B%24%2C%23 %00%7F%C2%80%DF%BF%E0%A0%80%EF%BF%BF undefinednull%25%5B%5D%3C%3E%22%7B%7D%7C%5C%5E%60'"
            (js "encodeURI('http://a.b/c d?e=f&g=h#i') + ' ' + encodeURIComponent('http://a.b/c d?e=f&g=h#i') + ' ' + encodeURIComponent('é中😀-_.!~*\\'()') + ' ' + encodeURI(';/?:@&=+$,#') + ' ' + encodeURIComponent(';/?:@&=+$,#') + ' ' + encodeURI('\\u0000\\u007f\\u0080߿ࠀ￿') + ' ' + encodeURIComponent() + encodeURI(null) + encodeURI('') + encodeURIComponent('%') + encodeURI('[]<>\"{}|\\\\^`')"))
  (is-equal "'URIError'"
            (js "(function(){ try { encodeURIComponent('\\ud800'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { encodeURI('\\udc00a'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { encodeURI('a\\ud800'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { encodeURI('\\ud800\\ud800'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { encodeURI('\\udc00\\ud800'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { encodeURIComponent(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'111111encodeURIunescape'"
            (js "'' + encodeURI.length + encodeURIComponent.length + decodeURI.length + decodeURIComponent.length + escape.length + unescape.length + encodeURI.name + unescape.name"))
  (is-equal "'!#$&'()*+,-./0123456789:;=?@ABCDEFGHIJKLMNOPQRSTUVWXYZ_abcdefghijklmnopqrstuvwxyz~'"
            (js "(function(){ var out = ''; for (var i = 32; i < 127; i++) { var ch = unescape('%' + i.toString(16)); if (encodeURI(ch) === ch) out += ch } return out })()"))
  (is-equal "'!'()*-.0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ_abcdefghijklmnopqrstuvwxyz~'"
            (js "(function(){ var out = ''; for (var i = 32; i < 127; i++) { var ch = unescape('%' + i.toString(16)); if (encodeURIComponent(ch) === ch) out += ch } return out })()"))
  (is-equal "'*+-./0123456789@ABCDEFGHIJKLMNOPQRSTUVWXYZ_abcdefghijklmnopqrstuvwxyz'"
            (js "(function(){ var out = ''; for (var i = 32; i < 127; i++) { var ch = unescape('%' + i.toString(16)); if (escape(ch) === ch) out += ch } return out })()")))

(deftest builtins-uri-decode
  (is-equal "'A%253B%252f%u4E2D%uD83D%uDE00%2523%25%20A%3B/%u4E2D%uD83D%uDE00%23%25%20a+b%20c%20%u4E2D%252f%252F%253b%253a%2540%2526%253d%252b%2524%252c%2523//%3B%3A@%26%3D+%24%2C%23%80%u07FF%u0800%uFFFF%uD800%uDC00%uDBFF%uDFFFabc2undefinednull'"
            (js "escape(decodeURI('%41%3B%2f%E4%B8%AD%F0%9F%98%80%23%25') + ' ' + decodeURIComponent('%41%3B%2f%E4%B8%AD%F0%9F%98%80%23%25') + ' ' + decodeURIComponent('a+b%20c') + ' ' + decodeURIComponent('%e4%b8%ad') + decodeURI('%2f%2F%3b%3a%40%26%3d%2b%24%2c%23') + decodeURIComponent('%2f%2F%3b%3a%40%26%3d%2b%24%2c%23') + decodeURI('%C2%80%DF%BF%E0%A0%80%EF%BF%BF%F0%90%80%80%F4%8F%BF%BF') + decodeURI('abc') + decodeURI('%00%7F').length + decodeURI() + decodeURIComponent(null))"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%4'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%G1'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%1G'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%E4%B8'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%E4%B8x'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%C0%80'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%C1%BF'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%E0%80%80'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%ED%A0%80'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%F0%80%80%80'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%F4%90%80%80'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%F8%80%80%80%80'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%80'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%BF'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%FF'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%E4%B8%41'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%E4%B8%'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURI('%E4%B8%4'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURIComponent('%E4B8AD'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'URIError'"
            (js "(function(){ try { decodeURIComponent('a%'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'0'"
            (js "(function(){ var bad = 0, hex = '0123456789ABCDEF'; function u(i) { return '%u' + hex[i >> 12] + hex[(i >> 8) & 15] + hex[(i >> 4) & 15] + hex[i & 15] } for (var i = 0; i < 0x10000; i += 97) { if (i >= 0xD800 && i < 0xE000) continue; var c = unescape(u(i)); if (decodeURIComponent(encodeURIComponent(c)) !== c || decodeURI(encodeURI(c)) !== c) bad++ } var a = unescape('%uD83D%uDE00'); if (decodeURIComponent(encodeURIComponent(a)) !== a) bad++; return bad })() + ''")))

(deftest builtins-escape
  (is-equal "'a%20b+c/d@e*f_g-h.i%E9%u4E2D%uD83D A%u4E2D%25zz%E9%E9%25u12%254 %u004%%4%u%AA%U0041%u00zz~~undefinednull%00%FF%u0100%uFFFF%25202'"
            (js "escape('a b+c/d@e*f_g-h.ié中\\ud83d') + ' ' + escape(unescape('%41%u4E2D%zz%u00e9%E9%u12%4')) + ' ' + unescape('%u004') + unescape('%') + unescape('%4') + unescape('%u') + unescape('%%41') + unescape('%u0041%U0041%u00zz') + unescape('%7e%7E') + escape() + unescape(null) + escape('') + escape('\\u0000ÿĀ￿') + escape('%20') + unescape(escape('😀')).length"))
  (is-equal "'TypeError'"
            (js "(function(){ try { escape(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { unescape(Symbol()); return 'no error' } catch (e) { return e.name } })()")))
