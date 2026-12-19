;;;; Tests of shapes: the objects the engine makes with shapes of its own
;;;; (arguments, iterator results, functions, regexps) must not depend on
;;;; how many transitions the program gave the shared root shapes.

(defpackage :clairn-tests/js/shapes
  (:use :cl :clairn/util :clairn/test)
  (:import-from :clairn-tests/js/engine #:*test-realm*)
  (:import-from :clairn-tests/js/unicode #:js))

(in-package :clairn-tests/js/shapes)

(defun js-after-fill (make text &optional (setup ""))
  "The value of the script TEXT in a fresh realm, run after SETUP and after
the root shape of the objects made by the expression MAKE got more than 512
transitions (the limit of a shape that is not a dictionary)."
  (let ((*test-realm* nil))
    (js (concatenate 'string setup
                     "; const keep = []; for (let i = 0; i < 600; i++) { const o = "
                     make "; o['k' + i] = 1; keep.push(o) }; "
                     text))))

(deftest shapes-arguments-after-many-transitions
  (is-equal "2" (js-after-fill "{}" "function g() { 'use strict'; return arguments.length } g(1, 2)"))
  (is-equal "'2 1'" (js-after-fill "{}" "function g(a) { a = 1; return arguments.length + ' ' + arguments[0] } g(5, 2)"))
  (is-equal "'2 5'" (js-after-fill "{}" "function g(a = 0) { a = 1; return arguments.length + ' ' + arguments[0] } g(5, 2)"))
  (is-equal "'3,4'" (js-after-fill "{}" "function g() { return [...arguments].join() } g(3, 4)"))
  ;; the objects made before still work
  (is-equal "'1 600 1'"
            (js-after-fill "{}" "function g() { return arguments.length } g(0) + ' ' + keep.length + ' ' + keep[599].k599")))

(deftest shapes-iterator-results-after-many-transitions
  (is-equal "'1 false'" (js-after-fill "{}" "function* g() { yield 1 } const r = g().next(); r.value + ' ' + r.done"))
  (is-equal "'7 false'" (js-after-fill "{}" "const r = [7].values().next(); r.value + ' ' + r.done"))
  (is-equal "'undefined true'" (js-after-fill "{}" "const r = new Map().entries().next(); r.value + ' ' + r.done")))

(deftest shapes-functions-after-many-transitions
  (let ((make "Object.create(Function.prototype)"))
    (is-equal "'A 0'" (js-after-fill make "class A {} A.name + ' ' + A.length"))
    (is-equal "'f 2'" (js-after-fill make "const f = function f(a, b) {}; f.name + ' ' + f.length"))
    (is-equal "'g 1'" (js-after-fill make "function* g(x) {} g.name + ' ' + g.length"))
    (is-equal "'h 0'" (js-after-fill make "async function h() {} h.name + ' ' + h.length"))
    (is-equal "'i 0'" (js-after-fill make "async function* i() {} i.name + ' ' + i.length"))
    (is-equal "'j 0'" (js-after-fill make "const j = () => 1; j.name + ' ' + j.length"))))

(deftest shapes-regexps-after-many-transitions
  (is-equal "'0 true 1'"
            (js-after-fill "Object.create(R.prototype)"
                           "const r = new R('a', 'g'); r.lastIndex + ' ' + r.test('a') + ' ' + r.lastIndex"
                           "class R extends RegExp {}"))
  (is-equal "'1 xay'" (js-after-fill "[]" "const m = /a/.exec('xay'); m.index + ' ' + m.input")))

(deftest shapes-computed-loads
  ;; Keys with the same length and initial, plus the empty key.
  (is-equal "'1,1,1,2,2,2,1,3,3,3'" (js "(()=>{
    let o={aa:1,ab:2,'':3}, a='aa',b='ab';
    return [a,a,a,b,b,b,a,'','',''].map(k=>o[k]).join()})()"))
  ;; Repeat each key at one site, then change the holder and descriptor.
  (is-equal "'1,1,1,2,3,4,5,6,6'" (js "(()=>{
    let read=(o,k)=>o[k], p={v:1},o=Object.create(p),key='v',a=[];
    for(let i=0;i<3;i++)a.push(read(o,key));
    p.v=2; a.push(read(o,key)); o.v=3; a.push(read(o,key));
    delete o.v; Object.setPrototypeOf(o,{v:4}); a.push(read(o,key));
    Object.defineProperty(o,key,{get(){return 5}}); a.push(read(o,key));
    let proxy=new Proxy(o,{get(){return 6}}); a.push(read(proxy,key),read(proxy,key));
    return a.join()})()"))
  (is-equal "'2,2,2,3,9,9,9,a'" (js "(()=>{
    let read=(o,k)=>o[k],a=[9,8],k='length',i='0';
    return [read(a,k),read(a,k),read(a,k),read('abc',k),
            read(a,i),read(a,i),read(a,i),read('abc',i)].join()})()")))
