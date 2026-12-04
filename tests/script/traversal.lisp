;;;; Traversal, ranges, the selection and aborting (written in Lisp:
;;;; src/script/traversal.lisp and range.lisp).

(defpackage :clairn-tests/script/traversal
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js #:js-all #:make-test-window)
  (:import-from :clairn/script))

(in-package :clairn-tests/script/traversal)

(defparameter *range-page*
  "<!doctype html><body><div id=d><p id=p1>Hello <b id=b>bold</b> world</p><p id=p2>second</p><!--c--></div></body>")

(deftest tree-walker-and-iterator
  (js-all *range-page*
    "var d = document.getElementById('d'); var tw = document.createTreeWalker(d, NodeFilter.SHOW_ELEMENT); var out = []; while (tw.nextNode()) out.push(tw.currentNode.id); out.join()" "p1,b,p2"
    "tw.previousNode().id + tw.parentNode().id + (tw.parentNode() === null) + tw.firstChild().id + tw.nextSibling().id + (tw.nextSibling() === null) + tw.previousSibling().id + tw.lastChild().id" "bp1falsep1p2truep1b"
    "(tw.root === d) + ',' + tw.whatToShow + ',' + tw.filter + ',' + NodeFilter.SHOW_ALL + ',' + NodeFilter.FILTER_SKIP" "true,1,null,4294967295,3"
    "var texts = document.createTreeWalker(d, NodeFilter.SHOW_TEXT, n => n.data.trim() == 'bold' ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT); out = []; while (texts.nextNode()) out.push(texts.currentNode.data); out.join('|')" "Hello | world|second"
    "var obj = document.createTreeWalker(d, NodeFilter.SHOW_COMMENT, {acceptNode(n) { return true }}); obj.nextNode().data" "c"
    "try { document.createTreeWalker(d, 1, () => { throw new RangeError('from filter') }).nextNode() } catch (e) { e.name + ':' + e.message }" "RangeError:from filter"
    "var it = document.createNodeIterator(d, NodeFilter.SHOW_ELEMENT); out = []; var n; while ((n = it.nextNode())) out.push(n.id); out.join() + it.previousNode().id + it.pointerBeforeReferenceNode" "d,p1,b,p2p2true"
    "var it2 = document.createNodeIterator(d); it2.nextNode(); it2.nextNode(); it2.nextNode(); it2.referenceNode.nodeName" "#text"
    "document.getElementById('p1').remove(); it2.referenceNode.id + ',' + it2.pointerBeforeReferenceNode + ',' + it2.nextNode().id" "d,false,p2"))

(deftest ranges
  (js-all *range-page*
    "var p1 = document.getElementById('p1'), b = document.getElementById('b'), t = p1.firstChild; var r = document.createRange(); (r.startContainer === document) + ',' + r.collapsed + ',' + (r instanceof Range) + (r instanceof AbstractRange)" "true,true,truetrue"
    "r.setStart(t, 2); r.setEnd(b.firstChild, 2); r.toString() + '|' + r.collapsed + '|' + r.commonAncestorContainer.id" "llo bo|false|p1"
    "var c = r.cloneContents(); c.childNodes.length + ':' + c.firstChild.data + ':' + c.lastChild.outerHTML + ':' + p1.textContent" "2:llo :<b id=\"b\">bo</b>:Hello bold world"
    "var o = document.createRange(); o.selectNode(b); r.compareBoundaryPoints(Range.START_TO_START, o) + ',' + r.compareBoundaryPoints(Range.END_TO_END, o) + ',' + r.comparePoint(t, 0) + ',' + r.comparePoint(t, 3) + ',' + r.isPointInRange(p1, 2) + ',' + r.intersectsNode(b) + ',' + r.intersectsNode(document.getElementById('p2'))" "-1,-1,-1,0,false,true,false"
    "try { r.setStart(t, 99) } catch (e) { e.name }" "IndexSizeError"
    "var x = r.extractContents(); x.textContent + '|' + p1.innerHTML + '|' + r.collapsed + '|' + (r.startContainer === p1) + r.startOffset" "llo bo|He<b id=\"b\">ld</b> world|true|true1"
    "r.insertNode(document.createElement('hr')); p1.innerHTML + '|' + r.endOffset" "He<hr><b id=\"b\">ld</b> world|2"
    "var s = document.createRange(); s.selectNodeContents(document.getElementById('p2')); var em = document.createElement('em'); s.surroundContents(em); document.getElementById('p2').innerHTML + s.toString()" "<em>second</em>second"
    "s.deleteContents(); document.getElementById('p2').innerHTML" ""
    "var f = document.createRange(); f.selectNode(b); var frag = f.createContextualFragment('<i>x</i>tail'); frag.childNodes.length + frag.firstChild.outerHTML" "2<i>x</i>"
    "var sr = new StaticRange({startContainer: p1, startOffset: 0, endContainer: p1, endOffset: 1}); sr.collapsed + ',' + (sr instanceof AbstractRange) + ',' + (sr instanceof Range)" "false,true,false"))

(deftest range-edge-cases
  (js-all "<!doctype html><body><div id=d><p id=a>x</p><p id=b>y</p></div><div id=w>one two. Three four.</div></body>"
    ;; replaceChild(x, x) removes x and inserts it again: the ranges move as for that
    "var d = document.getElementById('d'), a = document.getElementById('a'), r = document.createRange(); r.setStart(d, 0); r.setEnd(d, 2); var c = document.createRange(); c.setStart(a, 0); d.replaceChild(a, a); r.startOffset + ',' + r.endOffset + ',' + (c.startContainer === d) + c.startOffset + ',' + (d.firstChild === a)"
    "0,2,true0,true"
    ;; an Attr cannot be inserted, nor can a range rooted at an Attr take a node
    "var at = document.createAttribute('x'), ar = new Range(); ar.selectNodeContents(at); var out = []; for (const f of [() => ar.insertNode(document.createElement('i')), () => ar.surroundContents(document.createElement('i')), () => r.insertNode(document.createAttribute('y'))]) { try { f(); out.push('none') } catch (e) { out.push(e.name) } } out.join()"
    "HierarchyRequestError,HierarchyRequestError,HierarchyRequestError"
    ;; a clonable shadow root is cloned with its host (cloneNode, cloneContents)
    "var h = document.createElement('div'), sr = h.attachShadow({mode: 'open', clonable: true}); sr.innerHTML = '<b>in</b>'; d.appendChild(h); var k = h.cloneNode(false), cr = document.createRange(); cr.selectNode(h); var f = cr.cloneContents(); sr.clonable + ',' + k.shadowRoot.innerHTML + ',' + (k.shadowRoot !== sr) + ',' + f.firstChild.shadowRoot.innerHTML + ',' + (document.createElement('p').attachShadow({mode: 'open'}).clonable)"
    "true,<b>in</b>,true,<b>in</b>,false"
    ;; Range.expand
    "var t = document.getElementById('w').firstChild, e = document.createRange(); e.setStart(t, 5); e.expand('word'); var s1 = e.toString(); e.setStart(t, 12); e.collapse(true); e.expand('sentence'); s1 + '|' + e.toString()"
    "two|Three four."))

(deftest live-ranges
  (js-all "<!doctype html><body><p id=p>abcdef</p><p id=q><i>1</i><i>2</i><i>3</i></p></body>"
    "var t = document.getElementById('p').firstChild, q = document.getElementById('q'); var r = document.createRange(); r.setStart(t, 2); r.setEnd(t, 5); t.insertData(0, 'XX'); r.startOffset + ',' + r.endOffset" "4,7"
    "t.deleteData(0, 5); r.startOffset + ',' + r.endOffset + ',' + r.toString()" "0,2,de"
    "var tail = t.splitText(1); (r.endContainer === tail) + ',' + r.endOffset + ',' + r.toString()" "true,1,de"
    "var c = document.createRange(); c.setStart(q, 1); c.setEnd(q, 3); q.insertBefore(document.createElement('u'), q.firstChild); c.startOffset + ',' + c.endOffset" "2,4"
    "q.removeChild(q.firstChild); q.removeChild(q.lastChild); c.startOffset + ',' + c.endOffset" "1,2"
    "var inner = document.createRange(); inner.selectNodeContents(q.firstChild.firstChild); q.firstChild.remove(); (inner.startContainer === q) + ',' + inner.startOffset + ',' + inner.collapsed" "true,0,true"
    "document.getElementById('p').normalize(); (r.endContainer === t) + ',' + r.endOffset" "true,2"))

(deftest selection-and-abort
  (js-all *range-page*
    "var sel = getSelection(); (sel === document.getSelection()) + ',' + sel.rangeCount + ',' + sel.type + ',' + sel.isCollapsed" "true,0,None,true"
    "var b = document.getElementById('b'); sel.selectAllChildren(b); sel.rangeCount + sel.type + sel.toString() + (sel.anchorNode === b) + sel.focusOffset" "1Rangeboldtrue1"
    "sel.collapseToStart(); sel.type + sel.isCollapsed" "Carettrue"
    "var r = document.createRange(); r.selectNode(b); sel.removeAllRanges(); sel.addRange(r); (sel.getRangeAt(0) === r) + ',' + sel.containsNode(b.firstChild) + ',' + sel.toString()" "true,true,bold"
    "sel.setBaseAndExtent(b.firstChild, 3, b.firstChild, 1); sel.toString() + sel.direction; " "olbackward"
    "sel.empty(); sel.rangeCount" "0"
    "var ac = new AbortController(), log = []; ac.signal.onabort = e => log.push('on' + e.type + (e.target === ac.signal)); ac.signal.addEventListener('abort', () => log.push('listener')); (ac.signal instanceof AbortSignal) + ',' + (ac.signal instanceof EventTarget) + ',' + ac.signal.aborted + ',' + ac.signal.reason" "true,true,false,undefined"
    "ac.abort(); ac.abort(); log.join() + ',' + ac.signal.aborted + ',' + ac.signal.reason.name + ',' + (ac.signal.reason instanceof DOMException)" "onaborttrue,listener,true,AbortError,true"
    "try { ac.signal.throwIfAborted() } catch (e) { e.name }" "AbortError"
    "var a2 = new AbortController(); var any = AbortSignal.any([a2.signal]); a2.abort('why'); any.aborted + any.reason + AbortSignal.abort(7).reason" "truewhy7"
    "var done = []; AbortSignal.timeout(5).addEventListener('abort', e => done.push(e.target.reason.name)); 'x'" "x"
    "done.join()" "TimeoutError"
    "try { new AbortSignal() } catch (e) { e.constructor.name }" "TypeError"
    "new DOMParser().parseFromString('<p id=x>hi</p>', 'text/html').getElementById('x').textContent + new XMLSerializer().serializeToString(b)" "hi<b id=\"b\">bold</b>"
    "var xd = new DOMParser().parseFromString('<r xmlns=\"urn:x\"><Item a=\"1\"/></r>', 'application/xml'); xd.documentElement.namespaceURI + ',' + xd.documentElement.firstChild.localName + ',' + xd.contentType" "urn:x,Item,application/xml"
    "var bad = new DOMParser().parseFromString('<r><a></r>', 'text/xml').documentElement.firstChild; bad.localName + ',' + bad.namespaceURI" "parsererror,http://www.w3.org/1999/xhtml"))

(deftest opaque-range-offsets
  ;; createValueRange: the offsets follow setRangeText and the user's
  ;; editing as a live range does; value= collapses them; removal and a
  ;; change of type disconnect them
  (js-all "<!doctype html><body><input id=i value='Hello world'><textarea id=t>abc</textarea><input id=n type=number></body>"
    "var i = document.getElementById('i'), r = i.createValueRange(6, 11); [r instanceof AbstractRange, r.startContainer, r.startOffset, r.endOffset, r.collapsed].join()" "true,,6,11,false"
    "i.setRangeText('Big ', 6, 6); [r.startOffset, r.endOffset, i.value].join()" "6,15,Hello Big world"
    "i.setRangeText('', 0, 6); [r.startOffset, r.endOffset].join()" "0,9"
    "var c = i.createValueRange(5, 2); [c.startOffset, c.endOffset].join()" "5,5"
    "try { i.createValueRange(0, 99) } catch (e) { e.name }" "IndexSizeError"
    "try { document.getElementById('n').createValueRange(0, 0) } catch (e) { e.name }" "NotSupportedError"
    "i.value = i.value; [r.startOffset, r.endOffset].join()" "0,9"
    "i.value = 'other'; [r.startOffset, r.endOffset].join()" "0,0"
    "var t = document.getElementById('t'), q = t.createValueRange(1, 3); var log = []; t.addEventListener('input', () => log.push(q.startOffset + '-' + q.endOffset)); t.focus(); t.setSelectionRange(0, 0); 'ok'" "ok"
    "var s = i.createValueRange(1, 3); i.type = 'search'; [s.startOffset, s.endOffset].join()" "0,0"
    "t.remove(); [q.startOffset, q.endOffset].join()" "0,0"
    "var h = new Highlight(r, document.createRange()); [h.size, h.priority, h.type, CSS.highlights instanceof HighlightRegistry].join()" "2,0,highlight,true"
    "CSS.highlights.set('x', h); CSS.highlights.has('x') + ',' + CSS.highlights.highlightsFromPoint(0, 0).length" "true,0"))

(deftest opaque-range-user-editing
  ;; typing moves the boundaries before the input event is dispatched
  (let ((w (make-test-window "<!doctype html><body><textarea id=t>abcdef</textarea></body>")))
    (js w "var t = document.getElementById('t'), q = t.createValueRange(2, 4), log = []; t.addEventListener('beforeinput', () => log.push('b' + q.startOffset + '-' + q.endOffset)); t.addEventListener('input', () => log.push('i' + q.startOffset + '-' + q.endOffset)); t.focus(); t.setSelectionRange(0, 0)")
    (clairn/script:user-type-text w "XY")
    (is-equal "b2-4,i3-5,b3-5,i4-6" (js w "log.join()"))
    (js w "t.setSelectionRange(3, 5)")
    (clairn/script:user-key w :backspace)
    (is-equal "3,4" (js w "q.startOffset + ',' + q.endOffset"))))
