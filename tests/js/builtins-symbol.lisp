;;;; Tests of the built-ins: Symbol and Boolean.
;;;; The expected values are those of Node.js (V8).

(defpackage :clairn-tests/js/builtins-symbol
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/builtins-symbol)

(deftest builtins-symbol-constructor
  (is-equal "'Symbol(x)Symbol()dundefined0'"
            (js "Symbol('x').toString() + Symbol().toString() + Symbol('d').description + Symbol().description + Symbol('').description.length"))
  (is-equal "'symbolfalse0Symbol'"
            (js "typeof Symbol() + (Symbol('a') === Symbol('a')) + Symbol.length + Symbol.name"))
  (is-equal "'TypeError'"
            (js "(function(){ try { new Symbol(); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol() + ''; return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { `${Symbol()}`; return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'Symbol()Symbol(null)12o'"
            (js "Symbol(undefined).toString() + Symbol(null).toString() + Symbol(12).description + Symbol({toString(){return 'o'}}).description"))
  (is-equal "'Symbol(w)objecttruetrue'"
            (js "Object(Symbol('w')).toString() + (typeof Object(Symbol())) + (Object(Symbol.iterator) == Symbol.iterator) + (Object(Symbol.iterator).valueOf() === Symbol.iterator)"))
  (is-equal "'[object Symbol][object Symbol]'"
            (js "Object.prototype.toString.call(Symbol()) + Object.prototype.toString.call(Object(Symbol()))"))
  (is-equal "'true,true'"
            (js "(Object.getPrototypeOf(Symbol()) === Symbol.prototype) + ',' + (Symbol.prototype.constructor === Symbol)")))

(deftest builtins-symbol-registry
  (is-equal "'true,false,a,undefined'"
            (js "(Symbol.for('a') === Symbol.for('a')) + ',' + (Symbol.for('a') === Symbol('a')) + ',' + Symbol.for('a').description + ',' + Symbol.for().description"))
  (is-equal "'zz,undefined,undefined,1'"
            (js "Symbol.keyFor(Symbol.for('zz')) + ',' + Symbol.keyFor(Symbol.iterator) + ',' + Symbol.keyFor(Symbol('q')) + ',' + Symbol.keyFor(Symbol.for(1))"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol.keyFor('a'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol.keyFor(); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol.for(Symbol()); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'1,1,for,keyFor'"
            (js "(Symbol.for.length) + ',' + Symbol.keyFor.length + ',' + Symbol.for.name + ',' + Symbol.keyFor.name")))

(deftest builtins-symbol-well-known
  (is-equal "'symbolSymbol.asyncIteratorfalsefalsefalse symbolSymbol.hasInstancefalsefalsefalse symbolSymbol.isConcatSpreadablefalsefalsefalse symbolSymbol.iteratorfalsefalsefalse symbolSymbol.matchfalsefalsefalse symbolSymbol.matchAllfalsefalsefalse symbolSymbol.replacefalsefalsefalse symbolSymbol.searchfalsefalsefalse symbolSymbol.speciesfalsefalsefalse symbolSymbol.splitfalsefalsefalse symbolSymbol.toPrimitivefalsefalsefalse symbolSymbol.toStringTagfalsefalsefalse symbolSymbol.unscopablesfalsefalsefalse '"
            (js "(function(){ var names = ['asyncIterator','hasInstance','isConcatSpreadable','iterator','match','matchAll','replace','search','species','split','toPrimitive','toStringTag','unscopables'], s = ''; for (var i = 0; i < names.length; i++) { var d = Object.getOwnPropertyDescriptor(Symbol, names[i]); s += (typeof d.value) + d.value.description + d.writable + d.enumerable + d.configurable + ' ' } return s })()"))
  (is-equal "'falsefalsefalse'"
            (js "(function(){ var d = Object.getOwnPropertyDescriptor(Symbol, 'prototype'); return '' + d.writable + d.enumerable + d.configurable })()")))

(deftest builtins-symbol-prototype
  (is-equal "'[Symbol.toPrimitive]1falsefalsetrueSymbolfalsefalsetruefunctionget descriptionundefinedfalsetrue'"
            (js "(function(){ var p = Symbol.prototype, s = ''; var d = Object.getOwnPropertyDescriptor(p, Symbol.toPrimitive); s += d.value.name + d.value.length + d.writable + d.enumerable + d.configurable; d = Object.getOwnPropertyDescriptor(p, Symbol.toStringTag); s += d.value + d.writable + d.enumerable + d.configurable; d = Object.getOwnPropertyDescriptor(p, 'description'); s += typeof d.get + d.get.name + d.set + d.enumerable + d.configurable; return s })()"))
  (is-equal "'symboltrue'"
            (js "(typeof Symbol.prototype[Symbol.toPrimitive].call(Symbol('q'))) + (Symbol.prototype[Symbol.toPrimitive].call(Object(Symbol.iterator)) === Symbol.iterator)"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol.prototype.toString.call('x'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol.prototype.valueOf.call({}); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol.prototype[Symbol.toPrimitive].call(1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Symbol.prototype.description; return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Object(Symbol()) + 1; return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'Symbol(b)00'"
            (js "Symbol.prototype.toString.call(Object(Symbol('b'))) + Symbol.prototype.toString.length + Symbol.prototype.valueOf.length"))
  (is-equal "'6,true,1'"
            (js "(function(){ var o = {}; var s = Symbol('k'); o[s] = 5; o[Object(s)] = o[s] + 1; return o[s] + ',' + (s in o) + ',' + Object.getOwnPropertySymbols(o).length })()"))
  (is-equal "'TypeError'"
            (js "(function(){ class S extends Symbol {} try { new S() } catch (e) { return e.name } })()")))

(deftest builtins-boolean
  (is-equal "'falsetruefalsefalsefalsetruefalsetruefalsetruetruefalse'"
            (js "'' + new Boolean(0).valueOf() + new Boolean('a') + Boolean(NaN) + Boolean(-0) + Boolean('') + Boolean(' ') + Boolean(null) + Boolean({}) + Boolean(0n) + Boolean(1n) + Boolean(Symbol()) + Boolean()"))
  (is-equal "'truefalsetruefalseobjectboolean'"
            (js "true.toString() + false.toString() + Boolean.prototype.toString.call(new Boolean(true)) + Boolean.prototype.valueOf.call(false) + typeof new Boolean(false) + typeof Boolean(1)"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Boolean.prototype.toString.call(1); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Boolean.prototype.valueOf.call('true'); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'TypeError'"
            (js "(function(){ try { Boolean.prototype.valueOf.call({}); return 'no error' } catch (e) { return e.name } })()"))
  (is-equal "'1Booleanfalse[object Boolean]true[object Boolean]'"
            (js "'' + Boolean.length + Boolean.name + Boolean.prototype.valueOf() + Object.prototype.toString.call(Boolean.prototype) + (Boolean.prototype.constructor === Boolean) + Object.prototype.toString.call(true)"))
  (is-equal "'yestruetruetrue'"
            (js "(function(){ class B extends Boolean { get yes() { return this.valueOf() ? 'yes' : 'no' } } var b = new B(1); return b.yes + (b instanceof Boolean) + (b instanceof B) + b })()"))
  (is-equal "'truthytruefalse'"
            (js "(new Boolean(false) ? 'truthy' : 'falsy') + (Object(true) == true) + (new Boolean(true) === true)")))
