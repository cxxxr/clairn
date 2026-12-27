;;;; Nodes, elements, collections, attributes, styles.

(defpackage :clairn-tests/script/dom
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js-all)
  (:import-from :clairn/platform)
  (:export #:fonts-available-p))

(in-package :clairn-tests/script/dom)

(defparameter *page*
  "<!doctype html><html><head><title>Test  page</title>
<style>.box { color: red; display: none } #a { margin-top: 4px }</style></head>
<body><div id=a class='x y' data-user-id=7>hello <b>world</b></div>
<ul id=list><li>one<li class=sel>two<li>three</ul>
<form id=f action='/go' name=ff><input name=q value=v><input type=checkbox name=c checked>
<select name=s><option value=1>A<option value=2 selected>B</select>
<textarea name=t>text</textarea><button id=btn>Go</button></form></body></html>")

(deftest node-basics
  (js-all *page*
    "document.title" "Test page"
    "document.nodeType + ' ' + document.nodeName + ' ' + document.documentElement.tagName" "9 #document HTML"
    "document.body.parentNode === document.documentElement" "true"
    "var a = document.getElementById('a'); a.textContent" "hello world"
    "a.firstChild.nodeType + a.firstChild.nodeName + a.lastChild.nodeName" "3#textB"
    "a.childNodes.length + ',' + a.children.length + ',' + a.childElementCount" "2,1,1"
    "a === document.querySelector('#a') && a === document.body.firstElementChild" "true"
    "a.contains(a.lastChild) + ',' + a.lastChild.contains(a) + ',' + a.isConnected" "true,false,true"
    "a.compareDocumentPosition(a.lastChild) + ',' + a.lastChild.compareDocumentPosition(a)" "20,10"
    "document.compatMode + ' ' + document.characterSet + ' ' + document.contentType" "CSS1Compat UTF-8 text/html"
    "document.doctype.name + document.readyState" "htmlcomplete"
    "a.ownerDocument === document && document.ownerDocument === null" "true"
    "Object.prototype.toString.call(a) + (a instanceof HTMLElement) + (a instanceof Node) + (a instanceof EventTarget)"
    "[object HTMLDivElement]truetruetrue"
    "typeof Node.ELEMENT_NODE + a.ELEMENT_NODE + Node.DOCUMENT_POSITION_CONTAINS" "number18"))

(deftest node-mutation
  (js-all *page*
    "var l = document.getElementById('list'); l.children.length" "3"
    "var li = document.createElement('li'); li.textContent = 'four'; l.appendChild(li) === li" "true"
    "l.children.length + l.lastElementChild.textContent" "4four"
    "l.insertBefore(li, l.firstChild); l.firstElementChild.textContent" "four"
    "l.removeChild(li); l.children.length + ',' + (li.parentNode === null)" "3,true"
    "var f = document.createDocumentFragment(); f.append('t', document.createElement('i')); l.append(f); l.lastChild.nodeName + f.childNodes.length" "I0"
    "l.lastChild.remove(); l.lastChild.remove(); l.children.length" "3"
    "l.children[0].after('x', document.createElement('hr')); l.children[1].tagName" "HR"
    "l.children[1].replaceWith(document.createElement('br')); l.children[1].tagName" "BR"
    "l.children[1].remove(); l.firstElementChild.nextSibling.remove(); l.children.length" "3"
    "try { l.appendChild(document.body) } catch (e) { e.name + e.code + (e instanceof DOMException) }" "HierarchyRequestError3true"
    "try { l.removeChild(document.body) } catch (e) { e.name }" "NotFoundError"
    "try { l.appendChild(null) } catch (e) { e.constructor.name }" "TypeError"
    "var c = l.cloneNode(true); c.children.length + ',' + (c === l) + ',' + c.isEqualNode(l) + ',' + c.id" "3,false,true,list"
    "l.replaceChildren(); l.childNodes.length" "0"
    "l.innerHTML = '<li>a</li><li>b</li>'; l.children.length + l.outerHTML" "2<ul id=\"list\"><li>a</li><li>b</li></ul>"
    "l.insertAdjacentHTML('beforeend', '<li>c</li>'); l.insertAdjacentHTML('afterbegin', '<li>z</li>'); l.textContent" "zabc"
    "l.textContent = 'plain <b>'; l.innerHTML" "plain &lt;b&gt;"
    "var t = document.createTextNode('abcdef'); t.splitText(2).data + t.data + t.length" "cdefab2"
    "t.appendData('X'); t.insertData(0, '>'); t.deleteData(1, 1); t.replaceData(0, 1, '<<'); t.data" "<<bX"
    "document.createComment('c').nodeType + document.createElementNS('http://www.w3.org/2000/svg', 'svg').namespaceURI" "8http://www.w3.org/2000/svg"
    "l.textContent = ''; l.append('a'); l.append('b'); l.normalize(); l.childNodes.length + l.firstChild.data" "1ab"))

(deftest attributes-and-classes
  (js-all *page*
    "var a = document.getElementById('a'); a.id + a.className + a.getAttribute('class')" "ax yx y"
    "a.setAttribute('TITLE', 't'); a.getAttribute('title') + a.title + a.hasAttribute('title')" "tttrue"
    "a.attributes.length + a.attributes[0].name + a.attributes.title.value + a.getAttributeNames().join()" "4idtid,class,data-user-id,title"
    "a.removeAttribute('title'); a.hasAttribute('title') + ',' + a.getAttribute('title')" "false,null"
    "a.toggleAttribute('hidden') + ',' + a.hidden + ',' + a.toggleAttribute('hidden') + ',' + a.hidden" "true,true,false,false"
    "a.classList.add('z', 'x'); a.classList.remove('y'); a.className + a.classList.length + a.classList.contains('z')" "x z2true"
    "a.classList.toggle('q') + ',' + a.classList.toggle('q') + ',' + a.classList.toggle('w', true) + ',' + [...a.classList].join('|')" "true,false,true,x|z|w"
    "a.classList.replace('w', 'v') + a.classList.item(2) + a.classList.value" "truevx z v"
    "try { a.classList.add('a b') } catch (e) { e.name }" "InvalidCharacterError"
    "a.dataset.userId + ',' + ('userId' in a.dataset) + ',' + Object.keys(a.dataset).join()" "7,true,userId"
    "a.dataset.fooBar = 'q'; delete a.dataset.userId; a.getAttribute('data-foo-bar') + a.hasAttribute('data-user-id')" "qfalse"
    "a.matches('div.x') + ',' + a.matches('p') + ',' + (a.lastChild.closest('#a') === a) + ',' + (a.closest('p') === null)" "true,false,true,true"
    "try { a.matches('!!') } catch (e) { e.name }" "SyntaxError"
    "document.querySelectorAll('li').length + ',' + document.getElementsByTagName('li').length + ',' + document.getElementsByClassName('sel')[0].textContent" "3,3,two"
    "var live = document.getElementsByTagName('li'); document.getElementById('list').appendChild(document.createElement('li')); live.length" "4"
    "[...document.querySelectorAll('li')].length + ',' + Array.from(live).length + ',' + typeof document.querySelectorAll('li').forEach" "4,4,function"))

(deftest styles
  (js-all *page*
    "var a = document.getElementById('a'); a.style.cssText" ""
    "a.style.color = 'blue'; a.style.marginLeft = '2px'; a.style.cssText + '|' + a.getAttribute('style')" "color: blue; margin-left: 2px;|color: blue; margin-left: 2px;"
    "a.style.setProperty('--x', '1'); a.style.getPropertyValue('--x') + a.style.length + a.style[0]" "13color"
    "a.style.removeProperty('color') + ',' + a.style.color + ',' + ('color' in a.style) + ',' + ('colour' in a.style)" "blue,,true,false"
    "a.style.margin = '1px 2px'; a.style.marginTop + a.style.marginRight + a.style.marginBottom" "1px2px1px"
    "a.style.display = 'bogus'; a.style.display" ""
    "a.setAttribute('style', 'width: 10px'); a.style.width + a.style.cssFloat" "10px"
    "var sheet = document.styleSheets[0]; sheet.cssRules.length + sheet.cssRules[0].selectorText + sheet.cssRules[0].style.color" "2.boxred"
    "sheet.insertRule('.box { display: inline }', sheet.cssRules.length); sheet.cssRules.length + sheet.cssRules[2].cssText" "3.box { display: inline; }"
    "sheet.deleteRule(2); sheet.cssRules.length" "2"
    "var s = document.createElement('style'); s.textContent = '.box { display: flex !important }'; document.head.appendChild(s); document.styleSheets.length + (s.sheet === document.styleSheets[1]).toString()" "2true"
    "s.remove(); document.styleSheets.length" "1"
    "CSS.supports('display', 'grid') + ',' + CSS.supports('display: bogus') + ',' + CSS.escape('a b')" "true,false,a\\ b"))

(deftest css-rules-without-invalid-selectors
  ;; rules whose selector is invalid are dropped (as Chrome's parser does)
  (js-all "<!doctype html><style>div::bogus { color: red }
#h::part(a)::part(b) { color: red } div::before:hover { color: red } p { color: blue }
@media screen { div::bogus { color: red } span { color: green } }
.x { color: red; &::bogus { color: blue } & .y { color: green } }</style>"
    "var sheet = document.styleSheets[0]; sheet.cssRules.length + ',' + sheet.cssRules[0].cssText" "3,p { color: blue; }"
    "sheet.cssRules[1].cssRules.length + '|' + sheet.cssRules[1].cssText" "1|@media screen {
  span { color: green; }
}"
    "sheet.cssRules[2].cssText" ".x {
  color: red;
  & .y { color: green; }
}"
    "sheet.insertRule('a {}', 1); sheet.cssRules[1].cssText" "a { }"
    "try { sheet.insertRule('div::bogus {}', 0); 'no' } catch (e) { e.name }" "SyntaxError"))

(defparameter *keyframes-page*
  "<!doctype html><style>
@keyframes fade { from {opacity:0; transform:translate(20px)} to {opacity:1; transform:none} }
@keyframes \"q x\" { 0%, 50% { color: red } bogus { color: blue } 120% { color: green }
100% { color: lime !important; top: 1px } }
</style><div id=d style='animation: fade 1s paused'>x</div>")

(deftest css-keyframes-rules
  (js-all *keyframes-page*
    "var k = document.styleSheets[0].cssRules[0]; k.cssText.split('\\n').join('|')" "@keyframes fade { |  0% { opacity: 0; transform: translate(20px); }|  100% { opacity: 1; transform: none; }|}"
    "k.cssRules.length + ',' + k.length + ',' + k.name + ',' + k.type + ',' + k.cssRules[0].type + ',' + k.cssRules[1].keyText + ',' + (k.cssRules[0].parentRule === k) + ',' + k[1].keyText" "2,2,fade,7,8,100%,true,100%"
    "k.cssRules[0].constructor.name + ',' + k.cssRules[0].style.opacity" "CSSKeyframeRule,0"
    "var q = document.styleSheets[0].cssRules[1]; q.name + '|' + q.cssText.split('\\n').join('|')" "q x|@keyframes q\\ x { |  0%, 50% { color: red; }|  100% { top: 1px; }|}"
    "k.appendRule('50% { opacity: 0.5 }'); k.appendRule('bogus { }'); k.cssRules.length + ',' + k.cssRules[2].keyText" "3,50%"
    "k.findRule('from').keyText + ',' + k.findRule('50%').keyText + ',' + k.findRule('nope') + ',' + (q.findRule('0%, 50%') === q.cssRules[0]) + ',' + q.findRule('50%, 0%')" "0%,50%,null,true,null"
    "k.deleteRule('to'); k.cssRules.length + ',' + k.cssRules[1].keyText" "2,50%"
    "k.cssRules[0].keyText = '10%, to'; k.cssRules[0].keyText" "10%, 100%"
    "try { k.cssRules[0].keyText = 'nope'; 'no' } catch (e) { e.name }" "SyntaxError"
    "k.name = 'fade2'; k.cssText.slice(0, 18)" "@keyframes fade2 {"))

(deftest css-font-face-rule-text
  ;; (as Chrome: one space after @font-face, the family quoted when it is not
  ;; an identifier, invalid descriptors dropped, a repeated one moved to the end)
  (js-all "<!doctype html><style>
@font-face { font-family: JetBrains Mono; src: url(a.woff2) format(woff2), local(Foo Bar), url(b) format(bogus); font-weight: var(--w); font-display: Swap; unicode-range: U+0000-00FF, u+4??; }
@font-face { font-family: X; font-weight: bold; color: red; font-weight: 300; font-style: oblique -100deg; size-adjust: 90%; }
@font-face { font-family: serif; font-weight: 400 bold; font-stretch: 75% 125%; }
@page { margin: 1px }
</style>"
    "var r = document.styleSheets[0].cssRules; r[0].cssText" "@font-face { font-family: \"JetBrains Mono\"; src: url(\"a.woff2\") format(\"woff2\"), local(\"Foo Bar\"); font-display: swap; unicode-range: U+0-FF, U+400-4FF; }"
    "r[1].cssText" "@font-face { font-family: X; font-weight: 300; size-adjust: 90%; }"
    "r[2].cssText" "@font-face { font-stretch: 75% 125%; }"
    "r[0].constructor.name + ',' + r[3].cssText" "CSSFontFaceRule,@page { margin: 1px; }"))

(defun fonts-available-p ()
  "False where text cannot be measured (clysm on Node.js, without a canvas)."
  (handler-case (clairn/platform:open-font '(:sans-serif) 16 400 nil) (error () nil)))

(deftest computed-styles
  (when (fonts-available-p)
    (js-all *page*
      "var a = document.getElementById('a'); a.setAttribute('style', 'width: 10px'); getComputedStyle(a).marginTop + ',' + getComputedStyle(a).display + ',' + getComputedStyle(a).getPropertyValue('width')" "4px,block,10px"
      "a.className = 'box'; getComputedStyle(a).display + ',' + getComputedStyle(a).color" "none,rgb(255, 0, 0)"
      "var sheet = document.styleSheets[0]; sheet.insertRule('.box { display: inline }', sheet.cssRules.length); getComputedStyle(a).display" "inline"
      "sheet.deleteRule(2); getComputedStyle(a).display" "none"
      "var s = document.createElement('style'); s.textContent = '.box { display: flex !important }'; document.head.appendChild(s); getComputedStyle(a).display" "flex"
      "s.remove(); getComputedStyle(a).display" "none")))

(deftest css-keyframes-rules-animate
  ;; the animations follow the changes of the keyframes
  (when (fonts-available-p)
    (js-all *keyframes-page*
      "var d = document.getElementById('d'); var k = document.styleSheets[0].cssRules[0]; getComputedStyle(d).opacity" "0"
      "k.cssRules[0].style.opacity = '0.5'; getComputedStyle(d).opacity" "0.5"
      "k.deleteRule('0%'); k.appendRule('0% { opacity: 0.25 }'); getComputedStyle(d).opacity" "0.25"
      "k.cssRules[1].keyText = '50%'; getComputedStyle(d).opacity" "1"
      "k.name = 'other'; getComputedStyle(d).opacity + ',' + d.getAnimations().length" "1,0")))

(deftest form-controls
  (js-all *page*
    "var f = document.getElementById('f'); f.elements.length + f.elements.q.value + f.q.value + f.length" "5vv5"
    "f.q.value = 'new'; f.q.value + f.q.getAttribute('value') + f.q.defaultValue" "newvv"
    "f.c.checked + ',' + f.c.value; " "true,on"
    "f.c.checked = false; f.c.checked + ',' + f.c.hasAttribute('checked') + ',' + f.c.defaultChecked" "false,true,true"
    "f.s.value + f.s.selectedIndex + f.s.options.length + f.s.options[1].selected + f.s.selectedOptions[0].text" "212trueB"
    "f.s.value = '1'; f.s.selectedIndex + f.s.options[0].selected.toString()" "0true"
    "f.t.value + f.t.defaultValue + f.t.type; " "texttexttextarea"
    "f.t.value = 'changed'; f.t.value + f.t.textContent" "changedtext"
    "new URLSearchParams(new FormData(f)).toString()" "q=new&s=1&t=changed"
    "f.reset(); f.q.value + f.c.checked + f.s.value + f.t.value" "vtrue2text"
    "f.action + ' ' + f.method + ' ' + document.forms[0].name + ' ' + (document.forms.length)" "https://example.com/go get ff 1"
    "document.getElementById('btn').type + document.getElementById('btn').form.id + f.q.form.id" "submitff"))

;;; what the web-platform-tests found (scripts/wpt-run)

(deftest dom-conformance-details
  (js-all "<!doctype html><body><div id=a><p>one</p><p>two</p></div><div id=b></div></body>"
    "try { document.createElement('a b') } catch (e) { e.name }" "InvalidCharacterError"
    "document.createElement('f}oo').localName + document.createElementNS('http://x/', 'p:q').tagName" "f}oop:q"
    "try { document.createElement('1x') } catch (e) { e.name }" "InvalidCharacterError"
    "document.implementation.createDocumentType('1foo', '', '').name + document.implementation.createHTMLDocument('t').URL" "1fooabout:blank"
    "var a = document.getElementById('a'), b = document.getElementById('b'); b.textContent = undefined; b.textContent = null; b.childNodes.length" "0"
    "var t = document.createTextNode('test'); t.substringData(4294967298, 1) + t.substringData(0, -1)" "stest"
    "var e = document.createElementNS('http://x/', 'p:e'); e.setAttributeNS('http://www.w3.org/2000/xmlns/', 'xmlns:q', 'http://q/'); e.lookupNamespaceURI('q') + e.lookupNamespaceURI('p') + e.lookupPrefix('http://q/') + document.createDocumentFragment().lookupNamespaceURI('xml')" "http://q/http://x/qnull"
    "var log = []; var mo = new MutationObserver(rs => rs.forEach(r => log.push(r.target.id + ':' + r.addedNodes.length + ':' + r.removedNodes.length))); mo.observe(a, {childList: true}); mo.observe(b, {childList: true}); a.textContent = 'x'; b.replaceChildren(a.firstChild, 'y'); 'ok'" "ok"
    "log.join()" "a:1:2,a:0:1,b:2:0"
    "try { new MutationObserver(() => 0).observe(a, {childList: true, attributeOldValue: true, attributes: false}) } catch (e) { e.constructor.name }" "TypeError"
    "var w = document.createTreeWalker(document.body, NodeFilter.SHOW_ELEMENT, n => true); w.firstChild().id + w.nextSibling().id + (w.root === document.body)" "abtrue"
    "b.innerHTML = '<i></i><u></u>'; var it = document.createNodeIterator(b); it.nextNode(); it.nextNode(); b.firstChild.remove(); it.referenceNode === b && it.nextNode().localName" "u"
    "with (a) { typeof remove + typeof append + typeof id }" "undefinedundefinedstring"
    "(document.createElement('font') instanceof HTMLFontElement) + Object.keys(document.getElementsByTagName('div')).join()" "true0,1"
    "a.setAttribute('k', 'v'); var attr = a.getAttributeNode('k'); a.removeAttribute('k'); String(attr.ownerElement)" "null"))

(deftest computed-style-resolved-values
  ;; used sizes in px, shorthands from their longhands, pseudo-elements;
  ;; without layout (no host) the values are the computed ones
  (when (fonts-available-p)
    (js-all "<!doctype html><style>#a { width: 30px; padding: 1px 6px; margin: 3px; border: 2px solid red; border-radius: 4px; position: relative; top: 5px }
#b::before { content: 'x'; color: rgb(1, 2, 3) } #b { color: rgb(9, 8, 7); gap: 4px 8px }</style><body><div id=a>A</div><div id=b>B</div><span id=d>D</span></body>"
      "var a = getComputedStyle(document.getElementById('a')); [a.width, a.paddingLeft, a.padding, a.margin, a.overflow, a.borderRadius, a.borderWidth, a.borderStyle, a.borderColor, a.border, a.flex].join('|')"
      "30px|6px|1px 6px|3px|visible|4px|2px|solid|rgb(255, 0, 0)|2px solid rgb(255, 0, 0)|0 1 auto"
      "a.gap + '|' + getComputedStyle(document.getElementById('b')).gap + '|' + a.backgroundPosition + '|' + a.transform" "normal|4px 8px|0% 0%|none"
      "var bb = getComputedStyle(document.getElementById('b'), '::before'); bb.content + '|' + bb.color + '|' + bb.display" "\"x\"|rgb(1, 2, 3)|inline"
      "var db = getComputedStyle(document.getElementById('b'), '::after'); db.content + '|' + db.color + '|' + db.display + '|' + db.width" "none|rgb(9, 8, 7)|inline|auto")))

(deftest move-before-and-transient-observers
  (js-all "<!doctype html><body><div id=a><x-m id=m></x-m><input id=i></div><div id=b></div></body>"
    "var log = []; customElements.define('x-m', class extends HTMLElement { connectedCallback() { log.push('c') } disconnectedCallback() { log.push('d') } connectedMoveCallback() { log.push('m') } }); var a = document.getElementById('a'), b = document.getElementById('b'), m = document.getElementById('m'), i = document.getElementById('i'); i.focus(); log.join()" "c"
    "b.moveBefore(m, null); b.moveBefore(i, m); log.join() + '|' + b.children.length + b.firstChild.id + '|' + (document.activeElement === i)" "c,m|2i|true"
    "try { b.moveBefore(document.createElement('p'), null) } catch (e) { e.name }" "HierarchyRequestError"
    "try { b.moveBefore(m, a) } catch (e) { e.name }" "NotFoundError"
    "var seen = []; var mo = new MutationObserver(rs => rs.forEach(r => seen.push(r.type + (r.target.id || r.target.nodeName)))); mo.observe(a, {subtree: true, childList: true, attributes: true}); var p = document.createElement('p'); p.id = 'p'; a.appendChild(p); a.removeChild(p); p.setAttribute('k', '1'); seen.length" "0"
    "seen.join()" "childLista,childLista,attributesp"
    "p.setAttribute('k', '2'); 0" "0"
    "seen.length" "3"))

(deftest computed-style-shorthands
  (when (fonts-available-p)
    (js-all "<!doctype html><style>#a { font: italic bold 20px/30px Arial, sans-serif; background: red; transition: opacity 0.3s 1s, color 2s; text-decoration: underline dotted red; list-style: square inside; border-radius: 10px 20px / 5px; grid-area: 1 / 2 / 3 / 4 } #b { border-radius: 1px 2px 3px 4px; grid-row: 1 / span 2 }</style><body><div id=a>A</div><div id=b>B</div></body>"
      "var a = getComputedStyle(document.getElementById('a')), b = getComputedStyle(document.getElementById('b')); a.font" "italic 700 20px / 30px Arial, sans-serif"
      "a.background" "rgb(255, 0, 0) none repeat scroll 0% 0% / auto padding-box border-box"
      "[a.transition, a.textDecoration, a.listStyle, a.borderRadius, a.gridArea].join('|')" "opacity 0.3s 1s, color 2s|underline dotted rgb(255, 0, 0)|inside none square|10px 20px / 5px|1 / 2 / 3 / 4"
      "[b.borderRadius, b.gridRow, b.gridColumn, b.textDecoration, b.transition, b.animation, b.outline].join('|')" "1px 2px 3px 4px|1 / span 2|auto|none|all|none|rgb(0, 0, 0) none 3px")))

(deftest rule-declarations-are-normalized
  ;; the values of a rule's declarations as Chrome writes them in cssText
  ;; and getPropertyValue (also in @keyframes and the style attribute)
  (js-all "<!doctype html><style>p { transform: translateY(20px) rotateZ(3deg); left: 0; margin: 0 auto; top: calc(1px + 2px); color: RED }
a { color: #FFF; border: 1PX Solid Blue; width: CALC(10% + 2px); min-width: calc(1in + 1px); font-family: Red,Arial; opacity: 0; flex: 1 1 0; animation-name: Fade; height: 1234.5678px; left: var(--X, 0) }
b { transform: translatey(0) SCALE(2) matrix(1,0,0,1,0,0); transition: opacity 0S EASE-IN }
@keyframes k { from { transform: translatey(1px); left: 0 } }</style><body><div style='color: RED; margin: 0; transform: rotatez(1deg)'></div></body>"
    "var r = document.styleSheets[0].cssRules; r[0].cssText"
    "p { transform: translateY(20px) rotateZ(3deg); left: 0px; margin: 0px auto; top: calc(3px); color: red; }"
    "r[1].cssText"
    "a { color: rgb(255, 255, 255); border: 1px solid blue; width: calc(10% + 2px); min-width: calc(97px); font-family: Red, Arial; opacity: 0; flex: 1 1 0px; animation-name: Fade; height: 1234.57px; left: var(--X, 0); }"
    "[r[2].style.getPropertyValue('transform'), r[2].style.transition, r[3].cssRules[0].cssText, document.querySelector('div').style.cssText].join('|')"
    "translateY(0px) scale(2) matrix(1, 0, 0, 1, 0, 0)|opacity ease-in|0% { transform: translateY(1px); left: 0px; }|color: red; margin: 0px; transform: rotateZ(1deg);"))

(deftest css-text-keeps-declarations-as-chrome
  ;; as Chrome: one declaration of each property, the shorthands of sides
  ;; written again from their longhands in the shortest form, the values of
  ;; other shorthands in Chrome's order and without the initial values
  (js-all "<!doctype html><style>a { background: #abc URL(x.png) No-Repeat; width: 1px; width: 2px; padding: 0 0 0 0; inset: 0; box-shadow: 0 0 2px Red; transition: opacity 0S EASE-IN }
b { padding: 1px; padding-left: 2px; top: 1px; right: 1px; bottom: 1px; left: 1px; overflow-x: hidden; overflow-y: hidden; gap: 1px; row-gap: 2px; margin-left: 1px; margin-right: 1px }
i { margin: 1px; margin-top: 1px !important; width: 1px !important; width: 2px; color: red; COLOR: blue }
q { animation: x 1s; transition: opacity 1s ease 0s, all; outline: 1px solid; flex: 2 3; flex-flow: row wrap; border-radius: 1px 2px 1px 2px; box-shadow: 1px 1px red inset; margin-inline: 1px 1px }</style>"
    "var r = document.styleSheets[0].cssRules; r[0].style.cssText"
    "background: url(\"x.png\") no-repeat rgb(170, 187, 204); width: 2px; padding: 0px; inset: 0px; box-shadow: red 0px 0px 2px; transition: opacity ease-in;"
    "r[1].style.cssText"
    "padding: 1px 1px 1px 2px; inset: 1px; overflow: hidden; gap: 2px 1px; margin-left: 1px; margin-right: 1px;"
    "r[2].style.cssText"
    "margin-right: 1px; margin-bottom: 1px; margin-left: 1px; margin-top: 1px !important; width: 1px !important; color: blue;"
    "r[3].style.cssText"
    "animation: 1s ease 0s 1 normal none running x; transition: opacity 1s, all; outline: solid 1px; flex: 2 3 0%; flex-flow: wrap; border-radius: 1px 2px; box-shadow: red 1px 1px inset; margin-inline: 1px;"
    "var d = document.createElement('div'); d.style.cssText = 'padding: 1px'; d.style.paddingLeft = '2px'; d.style.cssText + '|' + d.style.paddingLeft"
    "padding: 1px 1px 1px 2px;|2px"
    "d.style.removeProperty('padding-top'); d.style.cssText = d.style.cssText; d.style.cssText"
    "padding-right: 1px; padding-bottom: 1px; padding-left: 2px;"
    "d.style.cssText = 'gap: 3px 4px'; d.style.rowGap + ',' + d.style.columnGap"
    "3px,4px"))

(deftest css-text-writes-shorthands-from-longhands
  ;; as Chrome: a shorthand is split into its longhands and written again
  ;; from them when it can be, in Chrome's order; a shorthand with var()
  ;; leaves its other longhands empty
  (js-all "<!doctype html><div id=d></div>"
    "var d = document.getElementById('d'); ''"
    ""
    "d.style.cssText = 'border: 1px solid red; border-width: 2px'; d.style.cssText"
    "border: 2px solid red;"
    "d.style.cssText = 'border: 1px solid red; border-top-color: blue'; d.style.cssText"
    "border-width: 1px; border-style: solid; border-color: blue red red; border-image: none;"
    "d.style.cssText = 'border: thin dashed red; border-top-width: thick'; d.style.cssText"
    "border-width: thick thin thin; border-style: dashed; border-color: red; border-image: none;"
    "d.style.cssText = 'background: red; background-color: blue'; d.style.cssText"
    "background: blue;"
    "d.style.cssText = 'background: url(a.png) center'; d.style.cssText"
    "background: url(\"a.png\") center center;"
    "d.style.cssText = 'background: url(a.png) no-repeat 10px 20px / cover red'; d.style.cssText"
    "background: url(\"a.png\") 10px 20px / cover no-repeat red;"
    "d.style.cssText = 'background: url(a.png) red; background-position: 1px 2px'; d.style.cssText"
    "background: url(\"a.png\") 1px 2px red;"
    "d.style.cssText = 'background: red; background-size: cover'; d.style.cssText"
    "background:  0% 0% / cover red;"
    "d.style.cssText = 'background-position: top, 10%'; d.style.cssText"
    "background-position: center top, 10% center;"
    "d.style.cssText = 'margin: var(--x); margin-top: 1px'; d.style.cssText"
    "margin-right: ; margin-bottom: ; margin-left: ; margin-top: 1px;"
    "d.style.cssText = 'margin: 1px; margin-top: var(--x)'; d.style.cssText"
    "margin-right: 1px; margin-bottom: 1px; margin-left: 1px; margin-top: var(--x);"
    "d.style.cssText = 'border-top: var(--x); border-top-color: red'; d.style.cssText"
    "border-top-width: ; border-top-style: ; border-top-color: red;"
    "d.style.cssText = 'margin: var(--x) !important; margin-top: 1px'; d.style.cssText"
    "margin: var(--x) !important;"
    "d.style.cssText = 'font: italic bold 12px/1.5 serif; font-style: normal'; d.style.cssText"
    "font: bold 12px / 1.5 serif;"
    "d.style.cssText = 'list-style: inside; list-style-image: url(a.png)'; d.style.cssText"
    "list-style: inside url(\"a.png\");"
    "d.style.cssText = 'text-decoration: underline dotted red 2px'; d.style.cssText"
    "text-decoration: underline 2px dotted red;"
    "d.style.cssText = 'outline: red; outline-width: 2px'; d.style.cssText"
    "outline: red 2px;"
    "d.style.cssText = 'flex: none; flex-shrink: 3'; d.style.cssText"
    "flex: 0 3 auto;"
    "d.style.cssText = 'columns: 10em; column-count: 2'; d.style.cssText"
    "columns: 10em 2;"
    "d.style.cssText = 'place-content: center; align-content: start'; d.style.cssText"
    "place-content: start center;"
    "d.style.cssText = 'grid-area: auto; grid-column-start: x'; d.style.cssText"
    "grid-area: auto / x / auto / auto;"
    "d.style.cssText = 'grid-column: 1 / 3; grid-column-start: auto'; d.style.cssText"
    "grid-column: auto / 3;"
    "d.style.cssText = 'transition: a 1s, b 2s; transition-duration: 3s'; d.style.cssText"
    "transition: a 3s, b;"
    "d.style.cssText = 'animation: x 1s; animation-duration: 2s'; d.style.cssText"
    "animation: 2s ease 0s 1 normal none running x;"
    "d.style.cssText = 'border: 1px solid red'; d.style.borderTopColor = 'blue'; d.style.borderTopColor = 'red'; d.style.cssText"
    "border: 1px solid red;"
    "d.style.cssText = 'background: url(a.png) red'; [d.style.backgroundColor, d.style.backgroundImage, d.style.background].join('|')"
    "red|url(\"a.png\")|url(\"a.png\") red"
    "d.style.removeProperty('background-image'); d.style.cssText"
    "background-position: initial; background-size: initial; background-repeat: initial; background-attachment: initial; background-origin: initial; background-clip: initial; background-color: red;"
    "d.style.cssText = 'margin: var(--x)'; d.style.marginTop + '|' + d.style.margin"
    "|var(--x)"
    "d.style.cssText = 'grid-area: a / b'; [d.style.gridRowEnd, d.style.gridColumnEnd, d.style.gridRow].join('|')"
    "a|b|a"))

(deftest css-text-writes-border-and-border-image-as-chrome
  ;; as Chrome: border without the initial values (or as its groups when
  ;; all are initial), border-image in full, the longhands of background
  ;; and font of a value with var(), and the order after border: inherit
  (js-all "<!doctype html><div id=d></div>"
    "var d = document.getElementById('d'); ''"
    ""
    "d.style.cssText = 'border: medium none currentcolor'; d.style.cssText"
    "border-width: medium; border-style: none; border-color: currentcolor; border-image: none;"
    "d.style.cssText = 'border: 1px solid currentcolor'; d.style.cssText"
    "border: 1px solid;"
    "d.style.cssText = 'border-top: 1px none'; d.style.cssText"
    "border-top: 1px;"
    "d.style.cssText = 'border-top: none'; d.style.cssText"
    "border-top-width: medium; border-top-style: none; border-top-color: currentcolor;"
    "d.style.cssText = 'border-image: url(a.png) 30'; d.style.cssText"
    "border-image: url(\"a.png\") 30 / 1 / 0 stretch;"
    "d.style.cssText = 'border-image: stretch url(a.png)'; d.style.cssText"
    "border-image: url(\"a.png\");"
    "d.style.cssText = 'border-image: url(a.png) fill 1 1 1 1 / 2px 2px / 0 round round'; d.style.cssText"
    "border-image: url(\"a.png\") 1 fill / 2px / 0 round;"
    "d.style.cssText = 'border-image: url(a.png) 30 / 2px / 1 space; border-image-slice: 10 fill'; d.style.cssText"
    "border-image: url(\"a.png\") 10 fill / 2px / 1 space;"
    "d.style.cssText = 'border: 1px solid red; border-image-outset: 2px'; d.style.cssText"
    "border-width: 1px; border-style: solid; border-color: red; border-image: none 100% / 1 / 2px stretch;"
    "d.style.cssText = 'border-image: url(a.png) 30'; d.style.borderImageWidth + '|' + d.style.borderImage"
    "1|url(\"a.png\") 30 / 1 / 0 stretch"
    "d.style.cssText = 'background: var(--x); background-color: red'; d.style.cssText"
    "background-image: ; background-position-x: ; background-position-y: ; background-size: ; background-repeat: ; background-attachment: ; background-origin: ; background-clip: ; background-color: red;"
    "d.style.cssText = 'font: var(--x); font-size: 3px'; d.style.cssText"
    "font-style: ; font-variant-ligatures: ; font-variant-caps: ; font-variant-numeric: ; font-variant-east-asian: ; font-variant-alternates: ; font-variant-position: ; font-variant-emoji: ; font-weight: ; font-stretch: ; line-height: ; font-family: ; font-optical-sizing: ; font-size-adjust: ; font-kerning: ; font-feature-settings: ; font-variation-settings: ; font-language-override: ; font-size: 3px;"
    "d.style.cssText = 'border: var(--x); border-image-slice: 3'; d.style.cssText"
    "border-top-color: ; border-top-style: ; border-top-width: ; border-right-color: ; border-right-style: ; border-right-width: ; border-bottom-color: ; border-bottom-style: ; border-bottom-width: ; border-left-color: ; border-left-style: ; border-left-width: ; border-image-source: ; border-image-width: ; border-image-outset: ; border-image-repeat: ; border-image-slice: 3;"
    "d.style.cssText = 'border: inherit; border-top-color: red'; d.style.cssText"
    "border-style: inherit; border-width: inherit; border-right-color: inherit; border-bottom-color: inherit; border-left-color: inherit; border-image: inherit; border-top-color: red;"
    "d.style.cssText = 'border: inherit; border-left-color: red'; d.style.cssText"
    "border-top: inherit; border-right: inherit; border-bottom: inherit; border-left-style: inherit; border-left-width: inherit; border-image: inherit; border-left-color: red;"
    "d.style.cssText = 'border: inherit; border-top: 1px solid red'; d.style.cssText"
    "border-right: inherit; border-bottom: inherit; border-left: inherit; border-image: inherit; border-top: 1px solid red;"
    "getComputedStyle(d).borderImageSlice"
    "100%"))

(deftest css-text-writes-initial-font-and-background-position-as-chrome
  ;; as Chrome: a shorthand of initial with a longhand given (some leave
  ;; out the initial longhands, border writes initial; margin is split),
  ;; font with a longhand that it cannot give as all its longhands,
  ;; background-position-x and -y in background, column-rule: none as medium
  (js-all "<!doctype html><div id=d></div>"
    "var d = document.getElementById('d'); ''"
    ""
    "d.style.cssText = 'outline: initial; outline-width: 1px'; d.style.cssText"
    "outline: 1px;"
    "d.style.cssText = 'background: initial; background-color: red'; d.style.cssText"
    "background: red;"
    "d.style.cssText = 'border-top: initial; border-top-width: 1px'; d.style.cssText"
    "border-top: 1px initial initial;"
    "d.style.cssText = 'border: initial; border-width: 1px'; d.style.cssText"
    "border: 1px initial initial;"
    "d.style.cssText = 'margin: initial; margin-top: 1px'; d.style.cssText"
    "margin-right: initial; margin-bottom: initial; margin-left: initial; margin-top: 1px;"
    "d.style.cssText = 'font: 12px serif; font-kerning: none'; d.style.cssText"
    "font-style: normal; font-variant-ligatures: normal; font-variant-caps: normal; font-variant-numeric: normal; font-variant-east-asian: normal; font-variant-alternates: normal; font-variant-position: normal; font-variant-emoji: normal; font-weight: normal; font-stretch: normal; font-size: 12px; line-height: normal; font-family: serif; font-optical-sizing: auto; font-size-adjust: none; font-feature-settings: normal; font-variation-settings: normal; font-language-override: normal; font-kerning: none;"
    "d.style.cssText = 'font: 12px serif; font-kerning: auto'; d.style.cssText"
    "font: 12px serif;"
    "d.style.cssText = 'font: inherit; font-size: 3px'; d.style.cssText"
    "font-style: inherit; font-variant-ligatures: inherit; font-variant-caps: inherit; font-variant-numeric: inherit; font-variant-east-asian: inherit; font-variant-alternates: inherit; font-variant-position: inherit; font-variant-emoji: inherit; font-weight: inherit; font-stretch: inherit; line-height: inherit; font-family: inherit; font-optical-sizing: inherit; font-size-adjust: inherit; font-kerning: inherit; font-feature-settings: inherit; font-variation-settings: inherit; font-language-override: inherit; font-size: 3px;"
    "d.style.cssText = 'background: url(a.png) red; background-position-x: 3px'; d.style.cssText"
    "background: url(\"a.png\") 3px red;"
    "[d.style.backgroundPositionX, getComputedStyle(d).backgroundPositionX].join('|')"
    "3px|3px"
    "d.style.cssText = 'background-position: right 10px top 5px, left'; [d.style.cssText, d.style.backgroundPositionY].join('|')"
    "background-position: right 10px top 5px, left center;|top 5px, center"
    "d.style.cssText = 'column-rule: none'; d.style.cssText"
    "column-rule: medium;"
    "d.style.cssText = 'column-rule: 1px solid red'; d.style.cssText"
    "column-rule: 1px solid red;"))

(deftest computed-style-newer-properties
  ;; values compared with Chrome (without a host the origins are not resolved to px)
  (when (fonts-available-p)
    (js-all "<!doctype html><style>#a { aspect-ratio: 16 / 9; filter: drop-shadow(red 0 0 2px) brightness(50%); font-feature-settings: \"kern\" 1; font-variant: none; columns: 2; zoom: 150%; white-space-collapse: preserve }
#b { aspect-ratio: auto 2 / 1; font-feature-settings: \"liga\" on, \"smcp\" off, \"ss01\" 2; font-variant: common-ligatures tabular-nums small-caps; columns: 100px 3; overscroll-behavior: auto contain; text-emphasis: dot red; white-space: nowrap }
#g { display: grid; grid-template-columns: repeat(3, 50px); width: 300px; height: 40px; transform-origin: left bottom } #n { display: none; grid-template-columns: 1fr 2fr; transform-origin: 10% 20% }</style><body><div id=a>A</div><div id=b>B</div><div id=g><i>1</i></div><div id=n></div></body>"
      "var s = id => getComputedStyle(document.getElementById(id)), a = s('a'), b = s('b'); [a.aspectRatio, a.filter, a.fontFeatureSettings, a.fontVariant, a.columns, a.zoom, a.whiteSpace, a.whiteSpaceCollapse].join('|')"
      "16 / 9|drop-shadow(rgb(255, 0, 0) 0px 0px 2px) brightness(0.5)|\"kern\"|none|2|1.5|pre-wrap|preserve"
      "[b.aspectRatio, b.fontFeatureSettings, b.fontVariant, b.columns, b.overscrollBehavior, b.textEmphasis, b.whiteSpace, b.textWrapMode].join('|')"
      "auto 2 / 1|\"liga\", \"smcp\" 0, \"ss01\" 2|common-ligatures small-caps tabular-nums|100px 3|auto contain|dot rgb(255, 0, 0)|nowrap|nowrap"
      "[a.touchAction, a.rotate, a.scale, a.printColorAdjust, a.textEmphasisPosition, a.scrollSnapType, a.backgroundBlendMode].join('|')"
      "auto|none|none|economy|over|none|normal"
      "var g = s('g'), n = s('n'); [g.gridTemplateColumns, g.transformOrigin, n.gridTemplateColumns, n.transformOrigin, n.perspectiveOrigin].join('|')"
      "50px 50px 50px|0% 100%|1fr 2fr|10% 20%|50% 50%"
      "[CSS.supports('touch-action', 'pan-x pan-y'), CSS.supports('touch-action', 'banana'), CSS.supports('scale', '2')].join()" "true,false,true")))

(deftest svg-interfaces
  (js-all "<!doctype html><svg id=s><a id=a href='/x'><circle id=c class='k' /></a></svg>"
    "var $ = id => document.getElementById(id); [$('a') instanceof SVGAElement, $('c') instanceof SVGCircleElement, $('c') instanceof SVGGeometryElement, $('s') instanceof SVGSVGElement, $('c') instanceof SVGAElement].join()"
    "true,true,true,true,false"
    "[$('a').href instanceof SVGAnimatedString, $('a').href.baseVal, $('c').className.baseVal].join()"
    "true,/x,k"
    "$('a').href.baseVal = '/y'; $('c').className.baseVal = 'm'; [$('a').getAttribute('href'), $('c').getAttribute('class')].join()"
    "/y,m"))
