;;;; Tests of the built-ins: String.  (The expected values agree with Node.js.)

(defpackage :clairn-tests/js/builtins-string
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-string)

(deftest string-constructor
  (is-equal "'12nullSymbol(s)string'"
            (js "String() + String(12) + String(null) + String(Symbol('s')) + typeof String(1)"))
  (is-equal "'object2btrue2'"
            (js "var so = new String('ab'); typeof so + so.length + so[1] + (so instanceof String) + Object.keys(so).length"))
  (is-equal "'xyxy2true'"
            (js "class MyString extends String { twice() { return this + this } } var ms = new MyString('xy'); ms.twice() + ms.length + (ms instanceof MyString)"))
  (is-equal "'HiA65535'"
            (js "String.fromCharCode(72, 105, 0x10041) + String.fromCharCode() + String.fromCharCode(-1).charCodeAt(0)"))
  (is-equal "'3a'"
            (js "String.fromCodePoint(0x1F600, 65).length + String.fromCodePoint(97)"))
  (is-equal "'RangeError'"
            (js "try { String.fromCodePoint(1.5) } catch (e) { e.name }"))
  (is-equal "'a\\n2bx1y2z'"
            (js "String.raw`a\\n${1 + 1}b` + String.raw({raw: ['x', 'y', 'z']}, 1, 2, 3)")))

(deftest string-access
  (is-equal "'acundefinedb'"
            (js "'abc'.at(0) + 'abc'.at(-1) + 'abc'.at(5) + 'abc'.charAt(1) + 'abc'.charAt(9) + 'abc'.charAt(-1)"))
  (is-equal "'98 NaN 99 97'"
            (js "'abc'.charCodeAt(1) + ' ' + 'abc'.charCodeAt(3) + ' ' + 'abc'.charCodeAt('2') + ' ' + 'abc'.charCodeAt()"))
  (is-equal "'128512 56832 undefined'"
            (js "'\\ud83d\\ude00'.codePointAt(0) + ' ' + '\\ud83d\\ude00'.codePointAt(1) + ' ' + 'a'.codePointAt(1)"))
  (is-equal "'cdef|de||bc'"
            (js "'abcdef'.slice(2) + '|' + 'abcdef'.slice(-3, -1) + '|' + 'abcdef'.slice(4, 2) + '|' + 'abcdef'.slice(1.9, '3')"))
  (is-equal "'bcd|ab|def|abcdef'"
            (js "'abcdef'.substring(4, 1) + '|' + 'abcdef'.substring(-2, 2) + '|' + 'abcdef'.substring(3) + '|' + 'abcdef'.substring(NaN, Infinity)"))
  (is-equal "'de|cdef||'"
            (js "'abcdef'.substr(-3, 2) + '|' + 'abcdef'.substr(2) + '|' + 'abcdef'.substr(1, 0) + '|' + 'abcdef'.substr(9, 1)"))
  (is-equal "'ab1nullabcq'"
            (js "'a'.concat('b', 1, null) + 'abc'.toString() + new String('q').valueOf()"))
  (is-equal "'TypeError'"
            (js "try { String.prototype.toString.call(1) } catch (e) { e.name }"))
  (is-equal "'TypeError'"
            (js "try { String.prototype.at.call(null, 0) } catch (e) { e.name }"))
  (is-equal "'3rue'"
            (js "String.prototype.charAt.call(1234, 2) + String.prototype.slice.call(true, 1)"))
  (is-equal "'b71bab80'"
            (js "var long = ''; for (var i = 0; i < 40; i++) long += 'ab'; long.charAt(79) + long.indexOf('ba', 70) + long.slice(-3) + long.length")))

(deftest string-search
  (is-equal "'4 7 0 5 3 -1'"
            (js "'hello world'.indexOf('o') + ' ' + 'hello world'.indexOf('o', 5) + ' ' + 'hello'.indexOf('') + ' ' + 'hello'.indexOf('', 9) + ' ' + 'hello'.indexOf('lo', -5) + ' ' + 'hello'.indexOf('x')"))
  (is-equal "'3 1 -1 5 0 -1'"
            (js "'canal'.lastIndexOf('a') + ' ' + 'canal'.lastIndexOf('a', 2) + ' ' + 'canal'.lastIndexOf('a', 0) + ' ' + 'canal'.lastIndexOf('') + ' ' + 'canal'.lastIndexOf('c', -5) + ' ' + 'canal'.lastIndexOf('x')"))
  (is-equal "'true false true true true false'"
            (js "'abc'.includes('bc') + ' ' + 'abc'.includes('bc', 2) + ' ' + 'abc'.startsWith('bc', 1) + ' ' + 'abc'.startsWith('') + ' ' + 'abc'.endsWith('ab', 2) + ' ' + 'abc'.endsWith('abcd')"))
  (is-equal "'TypeError'"
            (js "try { 'abc'.includes(/b/) } catch (e) { e.name }"))
  (is-equal "true"
            (js "var notRe = /b/; notRe[Symbol.match] = false; '/b/'.startsWith(notRe)"))
  (is-equal "'-1 1 0 0 -1 -1 -1'"
            (js "'a'.localeCompare('b') + ' ' + 'b'.localeCompare('a') + ' ' + 'a'.localeCompare('a') + ' ' + 'a\\u0301'.localeCompare('\\u00e1') + ' ' + 'a'.localeCompare('B') + ' ' + 'a'.localeCompare('A') + ' ' + '\\u00e9'.localeCompare('f')")))

(deftest string-transform
  (is-equal "'STRASSE 2 abc 304 ABC'"
            (js "'Stra\\u00dfe'.toUpperCase() + ' ' + '\\u0130'.toLowerCase().length + ' ' + 'ABC'.toLowerCase() + ' ' + 'i'.toLocaleUpperCase('tr').charCodeAt(0) + ' ' + 'abc'.toLocaleUpperCase()"))
  (is-equal "'[a b][a ][  a]truetrue'"
            (js "'[' + '  a b\\t\\n'.trim() + '][' + '  a '.trimStart() + '][' + '  a '.trimEnd() + ']' + (String.prototype.trimLeft === String.prototype.trimStart) + (String.prototype.trimRight === String.prototype.trimEnd)"))
  (is-equal "'005 abxyzxy ab [  ab] ab'"
            (js "'5'.padStart(3, '0') + ' ' + 'ab'.padEnd(7, 'xyz') + ' ' + 'ab'.padStart(1) + ' [' + 'ab'.padStart(4) + '] ' + 'ab'.padEnd(5, '')"))
  (is-equal "'ababab'"
            (js "'ab'.repeat(3) + 'x'.repeat(0) + ''.repeat(1e9)"))
  (is-equal "'RangeError'"
            (js "try { 'ab'.repeat(-1) } catch (e) { e.name }"))
  (is-equal "'RangeError'"
            (js "try { 'ab'.repeat(1e9) } catch (e) { e.name }"))
  (is-equal "'1 2 fi'"
            (js "'\\u0041\\u030a'.normalize().length + ' ' + '\\u00c5'.normalize('NFD').length + ' ' + '\\ufb01'.normalize('NFKC')"))
  (is-equal "'RangeError'"
            (js "try { 'a'.normalize('nfc') } catch (e) { e.name }"))
  (is-equal "'false true 65533'"
            (js "'a\\ud800'.isWellFormed() + ' ' + 'a\\ud83d\\ude00'.isWellFormed() + ' ' + 'a\\ud800'.toWellFormed().charCodeAt(1)"))
  (is-equal "'<a name=\"a&quot;b\">x</a><big>x</big><blink>x</blink><b>x</b><tt>x</tt><font color=\"red\">x</font><font size=\"3\">x</font><i>x</i><a href=\"u\">x</a><small>x</small><strike>x</strike><sub>x</sub><sup>x</sup>'"
            (js "'x'.anchor('a\"b') + 'x'.big() + 'x'.blink() + 'x'.bold() + 'x'.fixed() + 'x'.fontcolor('red') + 'x'.fontsize(3) + 'x'.italics() + 'x'.link('u') + 'x'.small() + 'x'.strike() + 'x'.sub() + 'x'.sup()")))

(deftest string-iteration
  (is-equal "[ 1, 2, 1, 1 ]"
            (js "var parts = []; for (var ch of 'a\\ud83d\\ude00b\\ud800') parts.push(ch.length); parts"))
  (is-equal "[ 'a', 'b', true, true, '[object String Iterator]' ]"
            (js "var si = 'ab'[Symbol.iterator](); [si.next().value, si.next().value, si.next().done, si.next().done, Object.prototype.toString.call(si)]"))
  (is-equal "'TypeError'"
            (js "try { ''[Symbol.iterator]().next.call({}) } catch (e) { e.name }"))
  (is-equal "3"
            (js "[...'abc'].length")))

(deftest string-split-replace
  (is-equal "[ 'a', 'b', '', 'c' ]"
            (js "'a,b,,c'.split(',')"))
  (is-equal "[ 'a', 'b' ]"
            (js "'a,b,,c'.split(',', 2)"))
  (is-equal "[ [ 'a', 'b', 'c' ], [ 'abc' ], [  ], [ '' ], [ '', '' ], [ 'a', 'b' ], [  ] ]"
            (js "['abc'.split(''), 'abc'.split(), ''.split(''), ''.split('x'), 'abc'.split('abc'), 'abc'.split('', 2), 'abc'.split('b', 0)]"))
  (is-equal "'a+b-c a+b+c _abc _a_b_c_ abc'"
            (js "'a-b-c'.replace('-', '+') + ' ' + 'a-b-c'.replaceAll('-', '+') + ' ' + 'abc'.replace('', '_') + ' ' + 'abc'.replaceAll('', '_') + ' ' + 'abc'.replace('x', 'y')"))
  (is-equal "'a[b|a|c|$|$1|$<n>]c'"
            (js "'abc'.replace('b', '[$&|$`|$\\'|$$|$1|$<n>]')"))
  (is-equal "'aB1abcb3cb a1c3'"
            (js "'abcb'.replace('b', function (m, i, s) { return m.toUpperCase() + i + s + arguments.length }) + ' ' + 'abcb'.replaceAll('b', function (m, i) { return i })"))
  (is-equal "'custom abc! custom abc7'"
            (js "'abc'.replace({ [Symbol.replace](s, r) { return 'custom ' + s + r } }, '!') + ' ' + 'abc'.split({ [Symbol.split](s, l) { return 'custom ' + s + l } }, 7)"))
  (is-equal "'aBc'"
            (js "'abc'.replace({ toString() { return 'b' } }, 'B')"))
  (is-equal "'TypeError'"
            (js "try { 'abc'.replaceAll(/b/, 'x') } catch (e) { e.name }"))
  (is-equal "'TypeError'"
            (js "try { 'abc'.matchAll(/b/) } catch (e) { e.name }"))
  (is-equal "'1 3 0 0'"
            (js "'a1b22'.match('\\\\d+')[0] + ' ' + 'a1b22'.search('\\\\d\\\\d') + ' ' + 'abc'.match()[0].length + ' ' + 'abc'.search()")))
