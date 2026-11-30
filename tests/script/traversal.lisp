;;;; Traversal, ranges, the selection and aborting (written in Lisp:
;;;; src/script/traversal.lisp and range.lisp).

(in-package :clairn.script.tests)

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
