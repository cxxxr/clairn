;;;; Tests of the built-ins: RegExp.  (The expected values agree with Node.js,
;;;; but where V8 does not read the property `flags`.)

(defpackage :clairn-tests/js/builtins-regexp
  (:use :cl :clairn.util :clairn.test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-regexp)

(deftest regexp-constructor
  (is-equal "'a+ gi truetruefalsefalsefalsefalsefalsefalse 0 /a+/gi'"
            (js "var re = new RegExp('a+', 'gi'); re.source + ' ' + re.flags + ' ' + re.global + re.ignoreCase + re.multiline + re.sticky + re.unicode + re.dotAll + re.hasIndices + re.unicodeSets + ' ' + re.lastIndex + ' ' + re"))
  (is-equal "[ true, false, false, 'g', 'y' ]"
            (js "var re1 = /x/g; [RegExp(re1) === re1, new RegExp(re1) === re1, RegExp(re1, 'i') === re1, new RegExp(re1).flags, new RegExp(re1, 'y').flags]"))
  (is-equal "[ '\\/', '[/]\\/', '\\n', '(?:)', '/(?:)/', 'null' ]"
            (js "[RegExp('/').source, RegExp('[/]\\\\/').source, RegExp('\\n').source, RegExp('').source, String(RegExp(undefined)), RegExp(null).source]"))
  (is-equal "'SyntaxError'"
            (js "try { new RegExp('(') } catch (e) { e.name }"))
  (is-equal "'SyntaxError'"
            (js "try { new RegExp('a', 'gg') } catch (e) { e.name }"))
  (is-equal "'SyntaxError'"
            (js "try { new RegExp('a', 'z') } catch (e) { e.name }"))
  (is-equal "[ 0, true, false, false, 1 ]"
            (js "var d = Object.getOwnPropertyDescriptor(/a/, 'lastIndex'); [d.value, d.writable, d.enumerable, d.configurable, Object.getOwnPropertyNames(/a/).length]"))
  (is-equal "[ '', '(?:)', undefined, '/(?:)/', true, '[object RegExp]' ]"
            (js "[RegExp.prototype.flags, RegExp.prototype.source, RegExp.prototype.global, String(RegExp.prototype), RegExp[Symbol.species] === RegExp, Object.prototype.toString.call(/a/)]"))
  (is-equal "'TypeError'"
            (js "try { Object.getOwnPropertyDescriptor(RegExp.prototype, 'global').get.call({}) } catch (e) { e.name }"))
  (is-equal "[ 'rx', true, 'g', 'aXcX', 0 ]"
            (js "class Rx extends RegExp { get tag() { return 'rx' } } var rx = new Rx('b', 'g'); [rx.tag, rx instanceof RegExp, rx.flags, 'abcb'.replace(rx, 'X'), rx.lastIndex]"))
  (is-equal "false"
            (js "function lit() { return /a/g } lit() === lit()"))
  (is-equal "[ 'b', 'i', 0, true ]"
            (js "var rc = /a/g; rc.lastIndex = 3; rc.compile('b', 'i'); [rc.source, rc.flags, rc.lastIndex, rc.test('B')]"))
  (is-equal "[ '\\x61\\.b', '\\x78\\x20y\\*', '_\\x2d' ]"
            (js "[RegExp.escape('a.b'), RegExp.escape('x y*'), RegExp.escape('_-')]")))

(deftest regexp-exec
  (is-equal "[ '42-x', '42', 'x', 3, 'on 42-x!', 3, 'x', null, [ '0', '1', '2', 'index', 'input', 'groups' ] ]"
            (js "var m = /(\\d+)-(?<word>[a-z]+)?/.exec('on 42-x!'); [m[0], m[1], m[2], m.index, m.input, m.length, m.groups.word, Object.getPrototypeOf(m.groups), Object.keys(m)]"))
  (is-equal "[ 3, undefined, undefined, true ]"
            (js "var m2 = /a(b)?(?<n>c)?/.exec('a'); [m2.length, m2[1], m2.groups.n, 1 in m2]"))
  (is-equal "null"
            (js "/a/.exec('b')"))
  (is-equal "[ [ 1, 2 ], [ 1, 2 ], undefined, [ 1, 2 ], [ '0', '1', '2', 'index', 'input', 'groups', 'indices' ] ]"
            (js "var md = /(?<x>b)(c)?/d.exec('abd'); [md.indices[0], md.indices[1], md.indices[2], md.indices.groups.x, Object.keys(md)]"))
  (is-equal "[ [ '0:1', '2:3', '3:4' ], 0 ]"
            (js "var rg = /a/g; var seen = []; var mm; while ((mm = rg.exec('aXaa'))) seen.push(mm.index + ':' + rg.lastIndex); [seen, rg.lastIndex]"))
  (is-equal "[ true, 2, false, 0 ]"
            (js "var ry = /a/y; ry.lastIndex = 1; [ry.test('ba'), ry.lastIndex, ry.test('ba'), ry.lastIndex]"))
  (is-equal "[ true, 7 ]"
            (js "var rn = /a/; rn.lastIndex = 7; [rn.test('a'), rn.lastIndex]"))
  (is-equal "[ 2, 3 ]"
            (js "var rv = /a/g; rv.lastIndex = { valueOf() { return 1 } }; [rv.exec('aba').index, rv.lastIndex]"))
  (is-equal "'TypeError'"
            (js "var rf = /a/g; Object.defineProperty(rf, 'lastIndex', { writable: false }); try { rf.exec('b') } catch (e) { e.name }"))
  (is-equal "[ true, false, true, false, true, true, true ]"
            (js "[/^.$/u.test('\\ud83d\\ude00'), /^.$/.test('\\ud83d\\ude00'), /\\p{Lu}/u.test('\\u00c9'), /[\\p{L}--[a-z]]/v.test('a'), /a.c/s.test('a\\nc'), /^b/m.test('a\\nb'), /A/i.test('a')]"))
  (is-equal "'TypeError'"
            (js "try { RegExp.prototype.exec.call({}, 'a') } catch (e) { e.name }"))
  (is-equal "'TypeError'"
            (js "try { RegExp.prototype.test.call(1, 'a') } catch (e) { e.name }"))
  (is-equal "[ true, false ]"
            (js "var fake = { exec(s) { return s == 'yes' ? {} : null } }; [RegExp.prototype.test.call(fake, 'yes'), RegExp.prototype.test.call(fake, 'no')]"))
  (is-equal "'TypeError'"
            (js "var bad = /a/; bad.exec = function () { return 1 }; try { bad.test('a') } catch (e) { e.name }")))

(deftest regexp-replace
  (is-equal "'aXc aXcaXc abc -a-b-c- 4'"
            (js "'abbbc'.replace(/b+/, 'X') + ' ' + 'abcabc'.replace(/b/g, 'X') + ' ' + 'abc'.replace(/x/g, 'X') + ' ' + 'abc'.replace(/(?:)/g, '-') + ' ' + '\\ud83d\\ude00'.replace(/(?:)/gu, '-').length"))
  (is-equal "'smith, john a[b|a|c|$|b|$2|b|b0]c 12/2020/'"
            (js "'john smith'.replace(/(\\w+)\\s(\\w+)/, '$2, $1') + ' ' + 'abc'.replace(/(b)/, '[$&|$`|$\\'|$$|$1|$2|$01|$10]') + ' ' + '2020-12'.replace(/(?<y>\\d+)-(?<m>\\d+)/, '$<m>/$<y>/$<zz>')"))
  (is-equal "'a<b,b,,1,abc,5>c'"
            (js "'abc'.replace(/(b)(z)?/g, function (m, a, b, i, s) { return '<' + [m, a, b, i, s, arguments.length] + '>' })"))
  (is-equal "'a(1)b(2)'"
            (js "'a1b2'.replace(/(?<d>\\d)/g, function () { var g = arguments[arguments.length - 1]; return '(' + g.d + ')' })"))
  (is-equal "'012 bbb abab XXab'"
            (js "'aaa'.replace(/a/g, function (m, i) { return i }) + ' ' + 'aaa'.replaceAll(/a/g, 'b') + ' ' + 'abab'.replace(/b/y, 'X') + ' ' + 'bbab'.replace(/b/gy, 'X')"))
  (is-equal "[ 'axcx', 3, 'aycy' ]"
            (js "var count = 0; var saved = RegExp.prototype.exec; RegExp.prototype.exec = function (s) { count++; return saved.call(this, s) }; var out = 'abcb'.replace(/b/g, 'x'); RegExp.prototype.exec = saved; [out, count, 'abcb'.replace(/b/g, 'y')]"))
  (is-equal "'abc'"
            (js "var own = /b/g; own.exec = function () { return null }; 'abc'.replace(own, 'x')"))
  (is-equal "'a[Qv]c'"
            (js "var obj = /b/; obj.exec = function () { return { index: 1, 0: 'b', length: 2, 1: 'Q', groups: { k: 'v' } } }; 'abc'.replace(obj, '[$1$<k>]')"))
  (is-equal "[ 'abc', [ 'flags', 'set 0', 'exec' ] ]"
            (js "var log = []; var o = { get flags() { log.push('flags'); return 'g' }, set lastIndex(v) { log.push('set ' + v) }, exec() { log.push('exec'); return null } }; [RegExp.prototype[Symbol.replace].call(o, 'abc', 'x'), log]"))
  (is-equal "[ 'axcb', 1 ]"
            (js "var fl = /b/g; var reads = 0; Object.defineProperty(fl, 'flags', { get() { reads++; return '' } }); ['abcb'.replace(fl, 'x'), reads]"))
  (is-equal "[ 1000, 3000 ]"
            (js "var big = ''; for (var i = 0; i < 1000; i++) big += 'xy'; var rep = big.replace(/x/g, ''); [rep.length, big.replace(/x/g, function () { return 'ab' }).length]")))

(deftest regexp-match-search-split
  (is-equal "[ [ '1', '22', '333' ], null, 3, null, 3, 4 ]"
            (js "['a1b22c333'.match(/\\d+/g), 'abc'.match(/z/g), 'abc'.match(/(b)(c)/).length, 'abc'.match(/z/), 'aAa'.match(/a/gi).length, 'abc'.match(/(?:)/g).length]"))
  (is-equal "[ 2, -1, 1, -1 ]"
            (js "['abc'.search(/c/), 'abc'.search(/z/), 'abc'.search(/b/g), 'abcb'.search(/b/y)]"))
  (is-equal "[ 1, 2 ]"
            (js "var rs = /b/g; rs.lastIndex = 2; ['abcb'.search(rs), rs.lastIndex]"))
  (is-equal "[ [ 'a', 'b', 'c', '' ], [ 'a', '1', 'b', '2' ], [ 'a', 'b', 'c' ], [  ], [ '' ], [ 'abc' ], [ 'a', 'b', 'c' ], [  ], 1 ]"
            (js "['a1b2c3'.split(/\\d/), 'a1b2c3'.split(/(\\d)/, 4), 'abc'.split(/(?:)/), ''.split(/(?:)/), ''.split(/a/), 'abc'.split(/$/), 'a, b ,c'.split(/\\s*,\\s*/), 'abc'.split(/b/, 0), '\\ud83d\\ude00'.split(/(?:)/u).length]"))
  (is-equal "[ 'A', undefined, 'B', 'bold', '/', 'B', 'and', undefined, 'CODE', 'coded', '/', 'CODE', '' ]"
            (js "'A<B>bold</B>and<CODE>coded</CODE>'.split(/<(\\/)?([^<>]+)>/)"))
  (is-equal "[ [ 'a', 'b' ], [ '-!' ] ]"
            (js "class Sp extends RegExp { exec(s) { var r = super.exec(s); if (r) r[0] = r[0] + '!'; return r } } ['a-b'.split(new Sp('-')), 'a-b'.match(new Sp('-', 'g'))]"))
  (is-equal "[ '1', 1, '22', true, '[object RegExp String Iterator]', 'function' ]"
            (js "var it = 'a1b22'.matchAll(/\\d+/g); var r1 = it.next(), r2 = it.next(), r3 = it.next(); [r1.value[0], r1.value.index, r2.value[0], r3.done, String(it), typeof it[Symbol.iterator]]"))
  (is-equal "[ 2, 2 ]"
            (js "var src = /a/g; src.lastIndex = 2; var it2 = 'aaaa'.matchAll(src); var n = 0; for (var x of it2) n++; [n, src.lastIndex]"))
  (is-equal "'TypeError'"
            (js "try { RegExp.prototype[Symbol.matchAll].call(/a/g, 'a').next.call({}) } catch (e) { e.name }")))

(deftest regexp-legacy-statics
  (is-equal "[ 'b', '', '', 'b', 'b', 'a', 'a', 'd', 'd', '', '', 'abd', 'abd' ]"
            (js "/(b)(c)?/.exec('abd'); [RegExp.$1, RegExp.$2, RegExp.$9, RegExp.lastMatch, RegExp['$&'], RegExp.leftContext, RegExp['$`'], RegExp.rightContext, RegExp[\"$'\"], RegExp.lastParen, RegExp['$+'], RegExp.input, RegExp.$_]"))
  (is-equal "[ '1', '2', '12' ]"
            (js "'x-12'.replace(/(\\d)(\\d)/, function () { return '' }); [RegExp.$1, RegExp.$2, RegExp.lastMatch]"))
  (is-equal "[ 'q', 'zz' ]"
            (js "/(q)/.test('zzq'); /nomatch/.test('zzq'); [RegExp.$1, RegExp.leftContext]"))
  (is-equal "[ '42', 'function' ]"
            (js "RegExp.input = 42; [RegExp.input, typeof Object.getOwnPropertyDescriptor(RegExp, '$1').get]"))
  (is-equal "'TypeError'"
            (js "try { Object.getOwnPropertyDescriptor(RegExp, '$1').get.call({}) } catch (e) { e.name }")))
