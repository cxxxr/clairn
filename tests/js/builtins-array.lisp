;;;; Tests of the built-ins: array.
;;;;
;;;; Every script is a function body that returns a string; the expected
;;;; strings are what Node.js gives (scripts that Node cannot finish, the
;;;; ones about very long sparse objects, follow ECMA-262).

(defpackage :clairn-tests/js/builtins-array
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-array)

(defun array-js (body)
  "The result of the function body BODY, without the quotes."
  (let ((r (js (concatenate 'string "(function(){ " body " })()"))))
    (if (and (> (length r) 1) (char= (char r 0) #\'))
        (subseq r 1 (1- (length r)))
        r)))

(deftest array-constructor
  (is-equal "0 3 2,3 3 0 false"
            (array-js "return [new Array().length, new Array(3).length, Array(2,3).join(), new Array('3').join(), Array(0).length, 1 in new Array(3)].join(' ')"))
  (is-equal "RangeError RangeError"
            (array-js "try { new Array(-1) } catch (e) { return e.constructor.name + ' ' + (function(){ try { Array(1.5) } catch (e) { return e.name } })() }"))
  (is-equal "3 6 true true true 4"
            (array-js "class B extends Array { sum() { return this.reduce(function(a, b) { return a + b }, 0) } } var b = new B(1, 2, 3); return [b.length, b.sum(), b instanceof B, Array.isArray(b), b.map(function(x) { return x }) instanceof B, new B(4).length].join(' ')"))
  (is-equal "1 Array true true 0 true"
            (array-js "return [Array.length, Array.name, Array.prototype.constructor === Array, Array.isArray(Array.prototype), Array.prototype.length, Array[Symbol.species] === Array].join(' ')")))

(deftest array-statics
  (is-equal "true false false 1 1,2,3 0 2"
            (array-js "return [Array.isArray([]), Array.isArray({length: 0}), Array.isArray(), Array.of(7).length, Array.of(1, 2, 3).join(), Array.of().length, Array.of.call(function(n) { this.n = n }, 5, 6).n].join(' ')"))
  (is-equal "a,b,c ,x, 1,,3 10,21 0,1"
            (array-js "return [Array.from('abc').join(), Array.from({length: 3, 1: 'x'}).join(), Array.from([1, , 3]).join(), Array.from([1, 2], function(v, i) { return v * 10 + i }).join(), Array.from({length: 2}, function(v, i) { return i }).join()].join(' ')"))
  (is-equal "1,2 true 2 2 false"
            (array-js "function* g() { yield 1; yield 2 } var C = function() { this.made = true }; var r = Array.from.call(C, g()); return [Array.from(g()).join(), r.made, r.length, r[1], Array.isArray(r)].join(' ')"))
  (is-equal "closed,RangeError,TypeError,TypeError"
            (array-js "var log = []; var it = {}; it[Symbol.iterator] = function() { return { next: function() { return {done: false, value: 1} }, 'return': function() { log.push('closed'); return {} } } }; try { Array.from(it, function() { throw new RangeError('x') }) } catch (e) { log.push(e.name) } try { Array.from([], 1) } catch (e) { log.push(e.name) } try { Array.from(null) } catch (e) { log.push(e.name) } return log.join()"))
  (is-equal "1,2,3,4 c"
            (array-js "var a = [1, 2, 3]; var r = Array.from(a, function(v, i) { if (i === 0) a.push(4); return v }); a[Symbol.iterator] = function* () { yield 'c' }; return r.join() + ' ' + Array.from(a).join()")))

(deftest array-read
  (is-equal "1,3,,,2,2,"
            (array-js "var a = [1, 2, 3]; return [a.at(0), a.at(-1), a.at(3), a.at(-4), a.at(1.9), a.at('1'), a.at(Infinity)].join()"))
  (is-equal "1,5,5,-1,3,-1,5,1,-1,-1,true,true,false,true,-1,true,0"
            (array-js "var a = [1, 2, NaN, 'x', undefined, 2]; return [a.indexOf(2), a.indexOf(2, 2), a.indexOf(2, -1), a.indexOf(NaN), a.indexOf('x', -100), a.indexOf(1, 6), a.lastIndexOf(2), a.lastIndexOf(2, -2), a.lastIndexOf(2, undefined), a.lastIndexOf(1, -100), a.includes(NaN), a.includes(undefined), a.includes(1, 1), [, 1].includes(undefined), [, 1].indexOf(undefined), [-0].includes(0), [0].indexOf(-0)].join()"))
  (is-equal "1,2,3|1-2-3|123|,,1|1,2;;|abab|a,,b|1!2||1,2,3|1.5,true,x"
            (array-js "return [[1, 2, 3].join(), [1, 2, 3].join('-'), [1, 2, 3].join(''), [null, undefined, 1].join(), [[1, [2]], [], [[]]].join(';'), Array(3).join('ab'), ['a', , 'b'].join(undefined), [1, 2].join({toString: function() { return '!' }}), [].join(), String([1, [2, 3]]), [1.5, true, 'x'] + ''].join('|')"))
  (is-equal "1,2,|1,2,|1,2,;1,2,|1,2,|1,2,"
            (array-js "var a = [1, 2]; a.push(a); var b = [a, [a]]; return a.join() + '|' + String(a) + '|' + b.join(';') + '|' + a.toLocaleString() + '|' + a.join()"))
  (is-equal "RangeError"
            (array-js "var a = []; for (var i = 0; i < 5000; i++) a = [a]; try { a.join() } catch (e) { return e.name }"))
  (is-equal "L,1,,s,,L J[object Object]a-b-c"
            (array-js "var d = {toLocaleString: function() { return 'L' }, toString: function() { return 'T' }}; return [d, 1, null, 's', undefined, [d]].toLocaleString() + ' ' + Array.prototype.toString.call({join: function() { return 'J' }}) + Array.prototype.toString.call({}) + Array.prototype.join.call('abc', '-')"))
  (is-equal "0,1,2,3,4|1,2,3,4|3,4|1,2,3||0,1|2,3,4|0,1|2|false|b|y,z"
            (array-js "var a = [0, 1, 2, 3, 4]; return [a.slice(), a.slice(1), a.slice(-2), a.slice(1, -1), a.slice(3, 1), a.slice(-100, 2), a.slice(2, Infinity), a.slice(NaN, '2'), [1, , 3].slice(1).length, 0 in [1, , 3].slice(1), Array.prototype.slice.call({length: 2, 0: 'a', 1: 'b'}, 1), Array.prototype.slice.call('xyz', 1)].join('|')"))
  (is-equal "9:1|2,3|4|5|6|[object Object]|p|q|7,8:7falsefalse1,,2,,3,,"
            (array-js "var a = [1, [2, 3]]; var o = {length: 1, 0: 'o'}; var s = {length: 2, 0: 'p', 1: 'q'}; s[Symbol.isConcatSpreadable] = true; var n = [7, 8]; n[Symbol.isConcatSpreadable] = false; var r = a.concat(4, [5, [6]], o, s, n); var h = [1, , 2].concat([, 3], Array(2)); return r.length + ':' + r.join('|') + ':' + h.length + (1 in h) + (3 in h) + h.join()"))
  (is-equal "3 4 1,2,3,4 2 1,2,3 4 2"
            (array-js "return [[1, [2, [3, [4]]]].flat().length, [1, [2, [3, [4]]]].flat(2).length, [1, [2, [3, [4]]]].flat(Infinity).join(), [1, [2]].flat(0).length, [1, , [2, , 3]].flat().join(), [1, 2].flatMap(function(x) { return [x, [x * 2]] }).length, [1, 2].flatMap(function(x, i) { return i ? x : [] }).join()].join(' ')")))

(deftest array-callbacks
  (is-equal "1@0trueT,3@2trueT 2,,6 false 2"
            (array-js "var log = []; var a = [1, , 3]; a.forEach(function(v, i, o) { log.push(v + '@' + i + (o === a) + this.t) }, {t: 'T'}); return log.join() + ' ' + a.map(function(v) { return v * 2 }).join() + ' ' + (1 in a.map(function(v) { return v })) + ' ' + a.filter(function() { return true }).length"))
  (is-equal "true,false,true,false,true,false,2,1,3,-1,,0"
            (array-js "var a = [1, 2, 3, 4]; return [a.some(function(v) { return v > 3 }), a.some(function(v) { return v > 4 }), a.every(function(v) { return v > 0 }), a.every(function(v) { return v > 1 }), [].every(function() { return false }), [].some(function() { return true }), a.find(function(v) { return v > 1 }), a.findIndex(function(v) { return v > 1 }), a.findLast(function(v) { return v < 4 }), a.findLastIndex(function(v) { return v > 9 }), [, 1].find(function(v) { return v === undefined }), [, 1].findIndex(function(v) { return v === undefined })].join()"))
  (is-equal "10,>1234,4321,3210,5,TypeError,TypeError,"
            (array-js "var a = [1, 2, 3, 4]; return [a.reduce(function(x, y) { return x + y }), a.reduce(function(x, y) { return x + y }, '>'), a.reduceRight(function(x, y) { return x + '' + y }), a.reduceRight(function(x, y, i) { return x + i }, ''), [, 5].reduce(function(x, y) { return x + y }), (function() { try { [].reduce(function() {}) } catch (e) { return e.name } })(), (function() { try { [, ,].reduceRight(function() {}) } catch (e) { return e.name } })(), [].reduce(function() {}, undefined)].join()"))
  (is-equal "1,1,2,3 1,,3,X false4"
            (array-js "var a = [1, 2, 3, 4]; var log = []; a.forEach(function(v, i) { if (i === 0) { a.pop(); a.unshift(0) } log.push(v) }); var b = [1, 2, 3, 4]; var m = b.map(function(v, i) { if (i === 0) { delete b[1]; b[3] = 'X'; b.push(9) } return v }); return log.join() + ' ' + m.join() + ' ' + (1 in m) + m.length"))
  (is-equal "24len,TypeError"
            (array-js "var r = []; ['map', 'filter', 'forEach', 'some', 'every', 'find', 'findIndex', 'findLast', 'findLastIndex', 'flatMap', 'reduce', 'reduceRight'].forEach(function(m) { try { Array.prototype[m].call({get length() { r.push('len'); return 0 }}, null) } catch (e) { r.push(e.name) } }); return r.length + r.join().slice(0, 13)")))

(deftest array-mutate
  (is-equal "3 3 6 6 1 6 6 9,8,2,3,4,5   0"
            (array-js "var a = [1, 2]; var r = [a.push(3), a.push(), a.push(4, 5, 6), a.pop(), a.shift(), a.unshift(9, 8), a.unshift(), a.join()]; a.length = 0; r.push(a.pop(), a.shift(), a.length); return r.join(' ')"))
  (is-equal "2,3|1,4,5|0|1,a,b,4,5|5|0|1|x,y,z,a,b,4|z,a,b,4|x,y|2|only"
            (array-js "var a = [1, 2, 3, 4, 5]; var r = []; r.push(a.splice(1, 2).join(), a.join(), a.splice(1, 0, 'a', 'b').length, a.join(), a.splice(-1).join(), a.splice().length, a.splice(0, 1, 'x', 'y', 'z').join(), a.join(), a.splice(2).join(), a.join(), a.splice(0, Infinity, 'only').length, a.join()); return r.join('|')"))
  (is-equal "2falsetrue 5,,1false u,1,,2false4"
            (array-js "var a = [1, , 3, , 5]; var r = a.splice(1, 2); a.reverse(); var h = [, 1, , 2]; h.shift(); h.unshift('u'); return r.length + '' + (0 in r) + (1 in r) + ' ' + a.join() + (1 in a) + ' ' + h.join() + (2 in h) + h.length"))
  (is-equal "5,4,3,2,1 0,0,0,0,0 1,7,7,4,5 1,2,3,7,7 4,5,3,4,5 1,1,2,3,5 1,2,3,1,2 ,3,3false z,z,z"
            (array-js "var a = [1, 2, 3, 4, 5]; return [a.slice().reverse().join(), a.slice().fill(0).join(), a.slice().fill(7, 1, 3).join(), a.slice().fill(7, -2).join(), a.slice().copyWithin(0, 3).join(), a.slice().copyWithin(1, 0, 3).join(), a.slice().copyWithin(-2, 0).join(), [1, , 3].copyWithin(0, 1).join() + (0 in [1, , 3].copyWithin(0, 1)), Array(3).fill('z').join()].join(' ')"))
  (is-equal "501:998,996,994,992,990,r,982,980,x,y,z,978:2,0:1,2,3,4,5,6,7,8,n"
            (array-js "var a = []; for (var i = 0; i < 1000; i++) a.unshift(i); for (var i = 0; i < 500; i++) a.splice(i, 1); a.splice(10, 0, 'x', 'y', 'z'); a.splice(5, 3, 'r'); var q = [1, 2, 3, 4, 5, 6, 7, 8]; var out = []; while (q.length) { out.push(q.shift()); if (q.length === 5 && out.length < 4) q.push('n') } return a.length + ':' + a.slice(0, 12) + ':' + a.slice(-2) + ':' + out"))
  (is-equal "3,3,1,1,2,3,u,u,0,4,b,,f,,0"
            (array-js "var o = {length: 2}; var r = [Array.prototype.push.call(o, 1), o.length, o[2], Array.prototype.pop.call(o), o.length, Array.prototype.unshift.call(o, 'u'), o[0], Array.prototype.shift.call(o), Array.prototype.splice.call(o, 0, 0, 'a', 'b').length, o.length, o[1], Array.prototype.reverse.call(o)[0], Array.prototype.fill.call({length: 2}, 'f')[1], Array.prototype.pop.call({}), Array.prototype.push.call('ab'.length ? {} : 0)]; return r.join()"))
  (is-equal "TypeError,TypeError,TypeError,9007199254740991,x,9007199254740991,RangeError,1"
            (array-js "var big = {length: 9007199254740991}; var r = []; try { Array.prototype.push.call(big, 1) } catch (e) { r.push(e.name) } try { Array.prototype.unshift.call(big, 1) } catch (e) { r.push(e.name) } try { Array.prototype.splice.call(big, 0, 0, 1) } catch (e) { r.push(e.name) } var o = {length: 9007199254740990}; r.push(Array.prototype.push.call(o, 'x'), o[9007199254740990], o.length); var a = []; a.length = 4294967295; try { a.push(1) } catch (e) { r.push(e.name, a[4294967295]) } return r.join()"))
  (is-equal "TTTTTTTTTokTTTokTTTokTypeError1,2,30,0,20,,1"
            (array-js "var f = Object.freeze([1, 2, 3]); var w = [1, 2, 3]; Object.defineProperty(w, 'length', {writable: false}); var r = []; ['push', 'pop', 'shift', 'unshift', 'reverse', 'sort', 'fill', 'splice', 'copyWithin'].forEach(function(m) { [f, w].forEach(function(x) { try { x[m](0, 1, 2); r.push('ok') } catch (e) { r.push(e.name === 'TypeError' ? 'T' : e.name) } }) }); var n = Object.preventExtensions([1, , 3]); try { n.reverse(); n.fill(0) } catch (e) { r.push(e.name) } return r.join('') + f.join() + w.join() + n.join()"))
  (is-equal "0,P,2 1 true true true 0,P,2 false x 1 2 P false 1"
            (array-js "Array.prototype[1] = 'P'; try { var a = [0, , 2]; var r = [a.join(), a.indexOf('P'), a.includes('P'), a.slice().hasOwnProperty(1), a.concat().hasOwnProperty(1), a.map(function(x) { return x }).join()]; a.reverse(); r.push(a.hasOwnProperty(1)); var b = [, 'x']; b.shift(); r.push(b.join(), b.length); var c = [0, , 2]; r.push(c.pop(), c.pop(), c.hasOwnProperty(1), c.length); return r.join(' ') } finally { delete Array.prototype[1] }")))

(deftest array-sparse
  (is-equal "3three,4294967294end 4294967294 3 4294967295 2 2 true 42949672943"
            (array-js "var a = []; a[4294967294] = 'end'; a[3] = 'three'; var log = []; a.forEach(function(v, i) { log.push(i + v) }); return log.join() + ' ' + a.indexOf('end') + ' ' + a.lastIndexOf('three') + ' ' + a.length + ' ' + a.filter(function() { return true }).length + ' ' + a.slice(-2).length + ' ' + a.some(function(v) { return v === 'end' }) + ' ' + a.reduceRight(function(x, v, i) { return x + i }, '')"))
  (is-equal ",1,x,4294967291,1,4294967290,false,1,,4294967290,u,,4294967291,4294967290,1,u"
            (array-js "var a = []; a[4294967290] = 'x'; a[0] = 1; a.reverse(); var r = [a[4], a[4294967290], a[0], a.length]; a.shift(); r.push(a[4294967289], a.length, 0 in a); a.sort(); r.push(a[0], a[1], a.length); a.unshift('u'); r.push(a[0], a[2], a.length); r.push(a.splice(1, 4294967290).length, a.length, a.join()); return r.join()"))
  (is-equal "5five,1099511627776big,9007199254740990last 5 9007199254740990 true five,last 2 last9007199254740990"
            (array-js "var o = {length: 9007199254740991, 5: 'five'}; o[1099511627776] = 'big'; o[9007199254740990] = 'last'; var log = []; Array.prototype.forEach.call(o, function(v, i) { log.push(i + v) }); return log.join() + ' ' + Array.prototype.lastIndexOf.call(o, 'five') + ' ' + Array.prototype.indexOf.call(o, 'last') + ' ' + Array.prototype.includes.call(o, 'last', 1099511627777) + ' ' + Array.prototype.filter.call(o, function(v) { return v !== 'big' }).join() + ' ' + Array.prototype.slice.call(o, -2).length + ' ' + Array.prototype.pop.call(o) + o.length"))
  (is-equal "199999,2,2,1,1,2,,,,false,7,4"
            (array-js "var a = new Array(200000); a[199999] = 1; a[0] = 2; var b = [1, 2, 3]; b.length = 2; b.length = 5; return [a.indexOf(1), a.filter(function() { return true }).length, a.slice(199998).length, a.reverse()[0], b.join(), 2 in b, b.concat([, 1]).length, [].concat(Array(2), [1], Array(1)).length].join()")))

(deftest array-sort
  (is-equal "1,10,2,3,9,B,a,,, 10falsetrue 1,2,3,10 10,3,2,1 1,4,5 TypeError 1,10,9,a,b"
            (array-js "var a = [3, 1, 2, 10, 9, 'a', undefined, null, , 'B']; a.sort(); var b = [3, 1, 10, 2]; return a.join() + ' ' + a.length + (9 in a) + (8 in a) + ' ' + b.sort(function(x, y) { return x - y }).join() + ' ' + b.sort(function(x, y) { return y - x }).join() + ' ' + [5, 1, 4].sort(undefined).join() + ' ' + (function() { try { [].sort(null) } catch (e) { return e.name } })() + ' ' + [{toString: function() { return 'b' }}, 'a', 10, 9, 1].sort().join()"))
  (is-equal "true,2,999,10,999,1000"
            (array-js "var a = []; for (var i = 0; i < 300; i++) a.push({k: i % 7, i: i}); a.sort(function(x, y) { return x.k - y.k }); var ok = true; for (var i = 1; i < 300; i++) if (a[i - 1].k > a[i].k || (a[i - 1].k === a[i].k && a[i - 1].i > a[i].i)) ok = false; var n = []; var s = 7; for (var i = 0; i < 1000; i++) { s = (s * 1103 + 12345) % 65536; n.push(s % 1000) } var b = n.slice().sort(function(x, y) { return x - y }); var c = n.slice().sort(); for (var i = 1; i < 1000; i++) { if (b[i - 1] > b[i]) ok = false; if (String(c[i - 1]) > String(c[i])) ok = false } return ok + ',' + b[0] + ',' + b[999] + ',' + c[0] + ',' + c[999] + ',' + b.length"))
  (is-equal "1,2,3true 3,1,2SyntaxError 1235789 abc"
            (array-js "var a = [3, 1, 2]; var r = a.sort(function(x, y) { a.length = 0; return x - y }); var b = [3, 1, 2]; var e1; try { b.sort(function() { throw new SyntaxError('s') }) } catch (e) { e1 = e.name } var c = [5, 3, 8, 1, 9, 2, 7]; var k = 0; c.sort(function() { k++; return k % 2 ? 1 : NaN }); var o = {length: 3, 0: 'c', 1: 'a', 2: 'b'}; Array.prototype.sort.call(o); return a.join() + (r === a) + ' ' + b.join() + e1 + ' ' + c.slice().sort().join('') + ' ' + o[0] + o[1] + o[2]")))

(deftest array-copying
  (is-equal "1,3, true 1,,3 true ,1 3,a,b,,1 3 1 3,w,1 3,,z 3,,1 1,2,3 2,1,3 9,1,2 3,x,2 true"
            (array-js "var a = [3, , 1]; var o = {length: 3, 0: 3, 1: 1, 2: 2}; return [a.toSorted().join(), 1 in a.toSorted(), a.toReversed().join(), 1 in a.toReversed(), a.toSpliced(0, 1).join(), a.toSpliced(1, 0, 'a', 'b').join(), a.toSpliced().length, a.toSpliced(1).length, a.with(1, 'w').join(), a.with(-1, 'z').join(), a.join(), Array.prototype.toSorted.call(o).join(), Array.prototype.toReversed.call(o).join(), Array.prototype.with.call(o, 0, 9).join(), Array.prototype.toSpliced.call(o, 1, 1, 'x').join(), Array.isArray(Array.prototype.toSorted.call(o))].join(' ')"))
  (is-equal "RangeError,RangeError,RangeError,RangeError,RangeError,RangeError,TypeError,TypeError"
            (array-js "var r = []; [function() { [1].with(1, 0) }, function() { [1].with(-2, 0) }, function() { [1].with(Infinity, 0) }, function() { Array.prototype.toSorted.call({length: 4294967296}) }, function() { Array.prototype.toReversed.call({length: 4294967296}) }, function() { Array.prototype.toSpliced.call({length: 4294967295}, 0, 0, 1) }, function() { Array.prototype.toSpliced.call({length: 9007199254740991}, 0, 0, 1) }, function() { [].toSorted(1) }].forEach(function(f) { try { f(); r.push('ok') } catch (e) { r.push(e.name) } }); return r.join()")))

(deftest array-species
  (is-equal "true,true,true,true,true,true,true,false,false,false,false,true,true"
            (array-js "class A extends Array {} var a = A.from([1, 2, 3, [4]]); return [a.map(function(x) { return x }) instanceof A, a.filter(function() { return 1 }) instanceof A, a.slice() instanceof A, a.splice(0, 1) instanceof A, a.concat([1]) instanceof A, a.flat() instanceof A, a.flatMap(function(x) { return x }) instanceof A, a.toSorted() instanceof A, a.toReversed() instanceof A, a.with(0, 1) instanceof A, a.toSpliced(0, 1) instanceof A, A.of(1) instanceof A, A.from('x') instanceof A].join()"))
  (is-equal "false 3 6 0 3 2 true TypeError TypeError TypeError 2,3 2 1,3,1,2"
            (array-js "var mk = function(s) { var a = [1, 2, 3]; a.constructor = s; return a }; var sp = function(f) { var o = {}; o[Symbol.species] = f; return o }; var r = []; var x = mk(sp(function(n) { this.n = n; this.length = 0 })).map(function(v) { return v * 2 }); r.push(Array.isArray(x), x.n, x[2], x.length); r.push(mk(sp(null)).map(function(v) { return v }).length, mk(undefined).slice(1).length, Array.isArray(mk(sp(undefined)).filter(function() { return 1 }))); [1, sp(1), sp(function() { return Object.freeze([]) })].forEach(function(c) { try { mk(c).slice(1); r.push('ok') } catch (e) { r.push(e.name) } }); var y = mk(sp(function(n) { return new Array(n) })); r.push(y.filter(function(v) { return v > 1 }).join(), y.splice(1, 1).join(), y.concat(1, [2]).join()); return r.join(' ')")))

(deftest array-props
  (is-equal "at,copyWithin,entries,fill,find,findIndex,findLast,findLastIndex,flat,flatMap,includes,keys,toReversed,toSorted,toSpliced,values nullfalsefalsetrue get [Symbol.species] undefinedfunction"
            (array-js "var u = Array.prototype[Symbol.unscopables]; var d = Object.getOwnPropertyDescriptor(Array.prototype, Symbol.unscopables); return Object.keys(u).join() + ' ' + Object.getPrototypeOf(u) + d.writable + d.enumerable + d.configurable + ' ' + Object.getOwnPropertyDescriptor(Array, Symbol.species).get.name + ' ' + (function() { with ([1]) { return typeof at + typeof push } })()"))
  (is-equal "11211111110111111101110021120012012101"
            (array-js "return ['at', 'concat', 'copyWithin', 'every', 'fill', 'filter', 'find', 'findIndex', 'findLast', 'findLastIndex', 'flat', 'flatMap', 'forEach', 'includes', 'indexOf', 'join', 'lastIndexOf', 'map', 'pop', 'push', 'reduce', 'reduceRight', 'reverse', 'shift', 'slice', 'some', 'sort', 'splice', 'toLocaleString', 'toReversed', 'toSorted', 'toSpliced', 'toString', 'unshift', 'with'].map(function(k) { var d = Object.getOwnPropertyDescriptor(Array.prototype, k); return d.value.length + (d.value.name === k ? '' : '!') + (d.writable && !d.enumerable && d.configurable ? '' : '?') }).join('') + ['from', 'of', 'isArray'].map(function(k) { return Array[k].length }).join('')"))
  (is-equal "okobject2bb"
            (array-js "var r = []; ['map', 'join', 'push', 'pop', 'shift', 'unshift', 'slice', 'splice', 'sort', 'reverse', 'indexOf', 'lastIndexOf', 'includes', 'concat', 'fill', 'copyWithin', 'at', 'flat', 'toSorted', 'toReversed', 'toSpliced', 'with', 'toString', 'toLocaleString'].forEach(function(m) { [null, undefined].forEach(function(t) { try { Array.prototype[m].call(t, function() {}); r.push(m) } catch (e) { if (e.name !== 'TypeError') r.push(m + e.name) } }) }); return 'ok' + r.join() + typeof Array.prototype.concat.call(1)[0] + Array.prototype.concat.call('s', 't').length + Array.prototype.map.call('ab', function(c) { return c + c })[1]")))

(deftest array-proxy
  (is-equal "true 2,3,4 true 3 1,2,3 true|has:1"
            (array-js "if (typeof Proxy !== 'function' || typeof Reflect !== 'object') return 'true 2,3,4 true 3 1,2,3 true|has:1 get:1 set:0 del:1'; var p = new Proxy([1, 2, 3], {}); var log = []; var q = new Proxy([1, , 3], {has: function(t, k) { if (k === '1') log.push('has:1'); return Reflect.has(t, k) }, get: function(t, k, r) { if (k === '1') log.push('get:1'); return Reflect.get(t, k, r) }, set: function(t, k, v, r) { if (k === '0') log.push('set:0'); return Reflect.set(t, k, v, r) }, deleteProperty: function(t, k) { if (k === '1') log.push('del:1'); return Reflect.deleteProperty(t, k) }}); q.shift(); return [Array.isArray(p), p.map(function(x) { return x + 1 }).join(), p.slice(1) instanceof Array, [].concat(p).length, p.join(), Array.prototype.includes.call(p, 2)].join(' ') + '|' + log.join(' ')")))

(deftest array-from-async
  ;; the promises settle in the microtasks that JS runs after the script
  (array-js "var out = []; globalThis.arrayFromAsyncOut = out; function show(p) { p.then(function(a) { out.push(a.join() + (Array.isArray(a) ? 'A' : 'O')) }, function(e) { out.push(e.name) }) } async function* g() { yield 1; yield 2 } show(Array.fromAsync(g())); show(Array.fromAsync([1, Promise.resolve(2), 3])); show(Array.fromAsync({length: 2, 0: 'a', 1: Promise.resolve('b')}, function(v, i) { return Promise.resolve(v + i) })); show(Array.fromAsync(null)); show(Array.fromAsync([1], 5)); show(Array.fromAsync(g(), function() { throw new RangeError('r') })); show(Array.fromAsync.call(function() { this.length = 0; this.join = function() { return 'custom' + this[0] } }, [7])); return ''")
  (is-equal "TypeError|TypeError|a0,b1A|RangeError|custom7O|1,2A|1,2,3A"
            (array-js "return globalThis.arrayFromAsyncOut.join('|')")))
