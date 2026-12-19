;;;; Tests of <canvas> and its 2D context (src/canvas/, src/script/canvas.lisp):
;;;; what is drawn, read back through getImageData.  Text needs the
;;;; platform's fonts, which the tests on clysm (Node.js) do not have.

(defpackage :clairn-tests/script/canvas
  (:use :cl :clairn/test)
  (:import-from :clairn-tests/script/support #:js #:js-all #:make-test-window)
  (:import-from :clairn/canvas)
  (:import-from :clairn/dom)
  (:import-from :clairn/script)
  (:import-from :clairn/compress))

(in-package :clairn-tests/script/canvas)

(defparameter +canvas-page+
  "<!doctype html><canvas id=c width=100 height=60></canvas>
<script>
var x = c.getContext('2d');
function px(px, py) { return Array.from(x.getImageData(px, py, 1, 1).data).join(':'); }
function clear() { x.reset(); }
</script>")

(deftest canvas-rectangles
  (js-all +canvas-page+
    "x instanceof CanvasRenderingContext2D && x.canvas === c && c.getContext('2d') === x" "true"
    "px(5, 5)" "0:0:0:0"
    "x.fillStyle = 'red'; x.fillRect(10, 10, 20, 10); px(10, 10) + ' ' + px(29, 19) + ' ' + px(30, 10) + ' ' + px(9, 10)"
    "255:0:0:255 255:0:0:255 0:0:0:0 0:0:0:0"
    "x.clearRect(15, 12, 5, 5); px(16, 13) + ' ' + px(12, 13)" "0:0:0:0 255:0:0:255"
    ;; a 1px line on the half pixel covers whole pixels
    "clear(); x.strokeStyle = '#0000ff'; x.lineWidth = 1; x.strokeRect(40.5, 10.5, 10, 10); px(40, 15) + ' ' + px(45, 15) + ' ' + px(50, 15)"
    "0:0:255:255 0:0:0:0 0:0:255:255"
    ;; half a pixel covered: half opaque
    "clear(); x.fillStyle = 'black'; x.fillRect(0, 0, 10.5, 5); px(10, 2).split(':')[3]" "128"))

(deftest canvas-vertical-bands
  ;; Repeated rows must stop at the fractional top and bottom of the hole.
  (js-all +canvas-page+
    "x.fillStyle='blue'; x.fillRect(0,0,100,60); x.rect(0,0,100,60); x.rect(10,10.4,20,20); x.fillStyle='red'; x.fill('evenodd'); [9,10,11,29,30,31].map(y=>px(15,y)).join(' ')"
    "255:0:0:255 102:0:153:255 0:0:255:255 0:0:255:255 153:0:102:255 255:0:0:255"
    "x.beginPath(); x.moveTo(0,0); x.lineTo(50,50); x.lineTo(0,50); x.fillStyle='white'; x.fill(); px(40,35)+' '+px(40,45)"
    "255:0:0:255 255:255:255:255"))

(deftest canvas-fractional-spans
  ;; Two spans share a pixel. Their combined coverage must stop at
  ;; the next boundary, even when a later row extends past it.
  (js-all +canvas-page+
    "x.rect(.25,0,.25,1); x.rect(.75,0,.5,1); x.rect(0,1,4,1); x.fill(); [px(0,0),px(1,0),px(2,0),px(1,1),px(2,1)].join(' ')"
    "0:0:0:128 0:0:0:64 0:0:0:0 0:0:0:255 0:0:0:255"
    "clear(); x.rect(98.5,0,4,1); x.rect(97,1,2,1); x.fill(); [px(98,0),px(99,0),px(98,1),px(99,1)].join(' ')"
    "0:0:0:128 0:0:0:255 0:0:0:255 0:0:0:0"))

(deftest canvas-changing-active-edges
  ;; More than 16 crossings. The shorter bars end before a new row of
  ;; bars begins, while the taller bars remain active.
  (js-all +canvas-page+
    "for(let i=0;i<10;i++){x.rect(10*i,0,4,i%2?30:10); x.rect(10*i+4,15,4,10)} x.fill('evenodd'); [5,12,20,27,32].map(y=>[2,6,12,16].map(t=>x.getImageData(t,y,1,1).data[3]?1:0).join('')).join(' ')"
    "1010 0010 0111 0010 0000"
    ;; The closing edge counts even without closePath. Repeated and
    ;; horizontal segments, including a whole flat subpath, contribute none.
    "clear(); x.moveTo(1,1); x.lineTo(5,1); x.lineTo(5,1); x.lineTo(1,5); x.moveTo(0,7); x.lineTo(4,7); x.lineTo(9,7); x.fill(); [px(1,2),px(4,3),px(2,7)].join(' ')"
    "0:0:0:255 0:0:0:0 0:0:0:0"
    ;; Both edges of the inner triangle meet exactly on a sample line.
    "clear(); x.rect(.1,0,1.1,4); x.moveTo(.2,.1); x.lineTo(.2,3); x.lineTo(1.2,3); x.closePath(); x.fill(); px(0,0)"
    "0:0:0:194"))

(deftest canvas-crossing-lines-and-joins
  (js-all +canvas-page+
    ;; Two edges change order halfway down, without either edge ending.
    "x.moveTo(0,0); x.lineTo(20,20); x.lineTo(0,20); x.lineTo(20,0); x.fill(); [px(9,2),px(2,9),px(9,17)].join(' ')"
    "0:0:0:255 0:0:0:0 0:0:0:255"
    ;; Skip coincident points and join the last segment to the first.
    "clear(); x.lineWidth=4; x.moveTo(5,5); x.lineTo(20,5); x.lineTo(20,5); x.lineTo(20,20); x.lineTo(5,20); x.lineTo(5,5); x.closePath(); x.stroke(); [px(3,3),px(21,3),px(10,10)].join(' ')"
    "0:0:0:255 0:0:0:255 0:0:0:0"
    "clear(); x.lineWidth=4; x.lineCap='square'; x.moveTo(5,5); x.lineTo(20,5); x.lineTo(20,20); x.stroke(); [px(3,3),px(21,21),px(22,21)].join(' ')"
    "0:0:0:255 0:0:0:255 0:0:0:0"))

(deftest canvas-sparse-composite
  ;; The gap between disjoint shapes and rows outside the clip must
  ;; keep the background, including the repeated rows of vertical edges.
  (js-all +canvas-page+
    "x.fillStyle='blue'; x.fillRect(0,0,100,60); x.rect(0,5,100,20); x.clip(); x.beginPath(); x.rect(1.5,1,3,9); x.rect(24,17,2,12); x.fillStyle='red'; x.globalAlpha=0.5; x.fill(); [px(1,6),px(2,9),px(9,13),px(24,23),px(24,25)].join(' ')"
    "64:0:191:255 128:0:127:255 0:0:255:255 128:0:127:255 0:0:255:255"))

(deftest canvas-mixed-coverage-runs
  ;; The gap and the two solid interiors share a tile with fractional
  ;; endpoints. The second interior continues into the next tile.
  (js-all +canvas-page+
    "c.width=180; x.fillStyle='blue'; x.fillRect(0,0,180,5); x.fillStyle='red'; x.rect(.5,0,30,5); x.rect(70.5,0,90,5); x.fill(); [0,1,30,31,70,127,128,160,161].map(i=>px(i,2)).join(' ')"
    "128:0:127:255 255:0:0:255 128:0:127:255 0:0:255:255 128:0:127:255 255:0:0:255 255:0:0:255 128:0:127:255 0:0:255:255"
    ;; A fractional clip and global opacity still scale the source twice.
    "x.beginPath(); x.rect(10.5,0,50,5); x.clip(); x.globalAlpha=.5; x.fillStyle='lime'; x.fillRect(0,0,180,5); [10,11,59,60,61].map(i=>px(i,2)).join(' ')"
    "191:64:0:255 127:128:0:255 0:128:127:255 0:64:191:255 0:0:255:255"))

(deftest canvas-full-background-and-lines
  (js-all +canvas-page+
    ;; Cover multiple tiles, including the partial tiles at the edges.
    "c.width=260; c.height=140; x.fillStyle='#123456'; x.fillRect(0,0,260,140); px(0,0)+' '+px(259,139)"
    "18:52:86:255 18:52:86:255"
    "x.fillStyle='blue'; x.fillRect(0,0,260,140); x.fillStyle='red'; x.fillRect(127,127,2,2); px(128,128)+' '+px(0,0)"
    "255:0:0:255 0:0:255:255"
    "x.save(); x.rect(0,0,1,1); x.clip(); x.fillRect(0,0,260,140); x.restore(); px(0,0)+' '+px(259,139)"
    "255:0:0:255 0:0:255:255"
    ;; A narrow diagonal crossing two tile boundaries in a mostly empty mask.
    "clear(); x.lineWidth=4; x.beginPath(); x.moveTo(-10,-5); x.lineTo(270,135); x.stroke(); px(128,64)+' '+px(256,128)+' '+px(30,80)"
    "0:0:0:255 0:0:0:255 0:0:0:0"
    ;; An offscreen centerline may still paint, and hit tests extend beyond the bitmap.
    "clear(); x.lineWidth=6; x.beginPath(); x.moveTo(-2,0); x.lineTo(-2,100); x.stroke(); px(0,50)+' '+px(1,50)"
    "0:0:0:255 0:0:0:0"
    "x.beginPath(); x.moveTo(-40,0); x.lineTo(-40,100); x.stroke(); x.isPointInStroke(-40,50)"
    "true"))

(deftest canvas-styles
  (js-all +canvas-page+
    "x.fillStyle = 'red'; x.fillStyle" "#ff0000"
    "x.fillStyle = 'rgba(0,0,255,0.5)'; x.fillStyle" "rgba(0, 0, 255, 0.5)"
    "x.fillStyle = 'bogus'; x.fillStyle" "rgba(0, 0, 255, 0.5)"
    "x.strokeStyle = 'hsl(120, 100%, 50%)'; x.strokeStyle" "#00ff00"
    "x.lineWidth = -1; x.lineWidth = 0; x.lineWidth" "1"
    "x.lineCap = 'round'; x.lineCap = 'bad'; x.lineCap" "round"
    "x.globalCompositeOperation = 'copy'; x.globalCompositeOperation = 'nope'; x.globalCompositeOperation" "copy"
    "x.font = 'italic 12px/30px Georgia'; x.font" "italic 12px Georgia"
    "x.font = 'nonsense'; x.font" "italic 12px Georgia"
    "x.setLineDash([1, 2, 3]); x.getLineDash().join()" "1,2,3,1,2,3"
    "x.setLineDash([1, -2]); x.getLineDash().length" "6"
    "clear(); x.fillStyle = 'rgba(255,0,0,0.3)'; x.fillRect(0, 0, 10, 10); px(5, 5)" "255:0:0:77"
    "clear(); x.globalAlpha = 0.5; x.fillStyle = 'red'; x.fillRect(0, 0, 10, 10); px(5, 5)" "255:0:0:128"))

(deftest canvas-paths
  (js-all +canvas-page+
    "x.beginPath(); x.arc(30, 30, 20, 0, Math.PI * 2); x.fill(); px(30, 30) + ' ' + px(30, 12) + ' ' + px(5, 5)"
    "0:0:0:255 0:0:0:255 0:0:0:0"
    ;; two squares, one inside the other: a hole by evenodd, none by nonzero
    "clear(); x.beginPath(); x.rect(0, 0, 40, 40); x.rect(10, 10, 20, 20); x.fill('evenodd'); px(20, 20) + ' ' + px(5, 5)"
    "0:0:0:0 0:0:0:255"
    "clear(); x.beginPath(); x.rect(0, 0, 40, 40); x.rect(10, 10, 20, 20); x.fill(); px(20, 20)" "0:0:0:255"
    "x.isPointInPath(20, 20) + ',' + x.isPointInPath(20, 20, 'evenodd') + ',' + x.isPointInPath(50, 20)" "true,false,false"
    ;; caps: butt ends at the point, square goes on by half the width
    "clear(); x.lineWidth = 10; x.beginPath(); x.moveTo(20, 20); x.lineTo(40, 20); x.stroke(); px(30, 16) + ' ' + px(42, 20) + ' ' + px(30, 26)"
    "0:0:0:255 0:0:0:0 0:0:0:0"
    "x.isPointInStroke(30, 18) + ',' + x.isPointInStroke(30, 30)" "true,false"
    "clear(); x.lineWidth = 10; x.lineCap = 'square'; x.beginPath(); x.moveTo(20, 20); x.lineTo(40, 20); x.stroke(); px(42, 20)"
    "0:0:0:255"
    ;; dashes leave gaps
    "clear(); x.lineWidth = 4; x.setLineDash([10, 10]); x.beginPath(); x.moveTo(0, 30); x.lineTo(100, 30); x.stroke(); px(5, 30) + ' ' + px(15, 30) + ' ' + px(25, 30)"
    "0:0:0:255 0:0:0:0 0:0:0:255"
    ;; curves, arcTo, ellipse and roundRect make closed shapes
    "clear(); x.beginPath(); x.moveTo(0, 50); x.bezierCurveTo(20, 0, 60, 0, 80, 50); x.fill(); px(40, 30) + ' ' + px(40, 5)"
    "0:0:0:255 0:0:0:0"
    "clear(); x.beginPath(); x.moveTo(0, 50); x.quadraticCurveTo(40, -10, 80, 50); x.fill(); px(40, 30)" "0:0:0:255"
    "clear(); x.beginPath(); x.ellipse(50, 30, 40, 10, 0, 0, Math.PI * 2); x.fill(); px(85, 30) + ' ' + px(50, 15)"
    "0:0:0:255 0:0:0:0"
    "clear(); x.beginPath(); x.roundRect(0, 0, 40, 40, 15); x.fill(); px(1, 1) + ' ' + px(20, 20)" "0:0:0:0 0:0:0:255"
    "clear(); x.beginPath(); x.moveTo(0, 0); x.arcTo(40, 0, 40, 40, 20); x.lineTo(40, 40); x.lineTo(0, 40); x.fill(); px(38, 2) + ' ' + px(30, 30)"
    "0:0:0:0 0:0:0:255"
    "x.beginPath(); try { x.arc(0, 0, -1, 0, 1); 'no' } catch (e) { e.name }" "IndexSizeError"
    ;; Path2D, with SVG path data
    "clear(); var p = new Path2D('M10 10 h 20 v 20 h -20 Z'); x.fill(p); px(20, 20) + ' ' + px(35, 20) + ' ' + x.isPointInPath(p, 20, 20)"
    "0:0:0:255 0:0:0:0 true"
    "clear(); var q = new Path2D(); q.rect(50, 0, 10, 10); var r = new Path2D(q); r.addPath(q, {e: 20}); x.fill(r); px(55, 5) + ' ' + px(75, 5)"
    "0:0:0:255 0:0:0:255"))

(deftest canvas-gradients-and-patterns
  (js-all +canvas-page+
    "function near(p, q) { p = p.split(':').map(Number); return q.every((v, i) => Math.abs(v - p[i]) <= 12); }" nil
    "var g = x.createLinearGradient(0, 0, 100, 0); g.addColorStop(0, 'red'); g.addColorStop(1, 'blue'); x.fillStyle = g; x.fillRect(0, 0, 100, 10); (x.fillStyle === g) + ' ' + near(px(0, 5), [255, 0, 0, 255]) + ' ' + near(px(99, 5), [0, 0, 255, 255])"
    "true true true"
    "var m = px(50, 5).split(':').map(Number); m[0] > 100 && m[0] < 160 && m[2] > 100 && m[2] < 160" "true"
    "try { g.addColorStop(2, 'red'); 'no' } catch (e) { e.name }" "IndexSizeError"
    "try { g.addColorStop(0.5, 'nope'); 'no' } catch (e) { e.name }" "SyntaxError"
    "clear(); var r = x.createRadialGradient(50, 30, 0, 50, 30, 20); r.addColorStop(0, 'white'); r.addColorStop(1, 'black'); x.fillStyle = r; x.fillRect(0, 0, 100, 60); near(px(50, 30), [255, 255, 255, 255]) + ' ' + px(90, 30)"
    "true 0:0:0:255"
    "clear(); var k = x.createConicGradient(0, 50, 30); k.addColorStop(0, 'red'); k.addColorStop(0.5, 'blue'); k.addColorStop(1, 'red'); x.fillStyle = k; x.fillRect(0, 0, 100, 60); near(px(90, 31), [255, 0, 0, 255]) + ' ' + near(px(10, 30), [0, 0, 255, 255])"
    "true true"
    ;; a pattern of a canvas
    "var t = document.createElement('canvas'); t.width = 2; t.height = 2; var tx = t.getContext('2d'); tx.fillStyle = 'lime'; tx.fillRect(0, 0, 1, 1); clear(); x.fillStyle = x.createPattern(t, 'repeat'); x.fillRect(0, 0, 10, 10); px(0, 0) + ' ' + px(1, 0) + ' ' + px(4, 4)"
    "0:255:0:255 0:0:0:0 0:255:0:255"
    "clear(); x.fillStyle = x.createPattern(t, 'no-repeat'); x.fillRect(0, 0, 10, 10); px(0, 0) + ' ' + px(4, 4)"
    "0:255:0:255 0:0:0:0"
    "try { x.createPattern(t, 'sideways'); 'no' } catch (e) { e.name }" "SyntaxError"))

(deftest canvas-state-and-transforms
  (js-all +canvas-page+
    "x.translate(10, 20); x.fillRect(0, 0, 5, 5); px(12, 22) + ' ' + px(2, 2)" "0:0:0:255 0:0:0:0"
    "var m = x.getTransform(); m.e + ',' + m.f + ',' + (m instanceof DOMMatrix)" "10,20,true"
    "x.save(); x.scale(2, 2); x.fillStyle = 'red'; x.restore(); x.fillStyle + ',' + x.getTransform().a" "#000000,1"
    "x.setTransform(1, 0, 0, 1, 0, 0); x.getTransform().e" "0"
    "clear(); x.translate(50, 30); x.rotate(Math.PI / 4); x.fillRect(-20, -2, 40, 4); x.resetTransform(); px(50, 30) + ' ' + px(60, 40) + ' ' + px(70, 30)"
    "0:0:0:255 0:0:0:255 0:0:0:0"
    ;; a clip, undone by restore
    "clear(); x.save(); x.beginPath(); x.rect(0, 0, 10, 10); x.clip(); x.fillRect(0, 0, 50, 50); x.restore(); x.fillStyle = 'red'; x.fillRect(40, 40, 5, 5); px(5, 5) + ' ' + px(20, 20) + ' ' + px(42, 42)"
    "0:0:0:255 0:0:0:0 255:0:0:255"
    ;; compositing
    "clear(); x.fillRect(0, 0, 20, 20); x.globalCompositeOperation = 'destination-out'; x.fillRect(10, 0, 20, 20); px(5, 5) + ' ' + px(15, 5)"
    "0:0:0:255 0:0:0:0"
    "clear(); x.fillRect(0, 0, 20, 20); x.globalCompositeOperation = 'copy'; x.fillStyle = 'red'; x.fillRect(30, 30, 5, 5); px(5, 5) + ' ' + px(31, 31)"
    "0:0:0:0 255:0:0:255"
    "clear(); x.fillStyle = 'red'; x.fillRect(0, 0, 20, 20); x.globalCompositeOperation = 'destination-over'; x.fillStyle = 'blue'; x.fillRect(10, 0, 20, 20); px(15, 5) + ' ' + px(25, 5)"
    "255:0:0:255 0:0:255:255"
    ;; a shadow
    "clear(); x.shadowColor = 'black'; x.shadowOffsetX = 30; x.fillStyle = 'red'; x.fillRect(0, 0, 10, 10); px(5, 5) + ' ' + px(35, 5)"
    "255:0:0:255 0:0:0:255"
    ;; a new width clears the bitmap and the state
    "x.fillStyle = 'red'; x.fillRect(0, 0, 10, 10); x.translate(5, 5); c.width = c.width; px(5, 5) + ' ' + x.fillStyle + ' ' + x.getTransform().e"
    "0:0:0:0 #000000 0"
    "c.width = 30; c.height = 20; x.getImageData(0, 0, 100, 100).data.length + ',' + px(40, 5)" "40000,0:0:0:0"))

(deftest canvas-origin-clean
  ;; a canvas that is not origin-clean (here marked as one that drew an
  ;; image of another origin) cannot be read, nor can those it is drawn on
  (let* ((w (make-test-window "<!doctype html><canvas id=a width=4 height=4></canvas>
<canvas id=b width=4 height=4></canvas><canvas id=c width=4 height=4></canvas>"))
         (a (clairn/dom:get-element-by-id (clairn/script:window-document w) "a")))
    (is-equal "1" (js w "a.getContext('2d').getImageData(0, 0, 1, 1).width"))
    (setf (getf (clairn/dom:node-plist a) :canvas-tainted) t)
    (is-equal "SecurityError" (js w "try { a.getContext('2d').getImageData(0, 0, 1, 1); 'no' } catch (e) { e.name }"))
    (is-equal "SecurityError" (js w "try { a.toDataURL(); 'no' } catch (e) { e.name }"))
    (is-equal "SecurityError" (js w "try { a.toBlob(() => {}); 'no' } catch (e) { e.name }"))
    (is-equal "true" (js w "c.getContext('2d').drawImage(c, 0, 0); c.toDataURL().startsWith('data:image/png')"))
    (is-equal "SecurityError" (js w "b.getContext('2d').drawImage(a, 0, 0); try { b.toDataURL(); 'no' } catch (e) { e.name }"))
    ;; (a new size clears the bitmap, not the flag)
    (is-equal "SecurityError" (js w "a.width = 8; try { a.toDataURL(); 'no' } catch (e) { e.name }"))
    ;; a pattern of it taints the canvas whose fill or stroke style it becomes
    (is-equal "ok" (js w "var d = document.createElement('canvas'); var p = d.getContext('2d').createPattern(a, 'repeat'); d.toDataURL(); 'ok'"))
    (is-equal "SecurityError" (js w "d.getContext('2d').strokeStyle = p; try { d.toDataURL(); 'no' } catch (e) { e.name }"))))

(deftest canvas-image-data
  (js-all +canvas-page+
    "var d = x.createImageData(2, 2); (d instanceof ImageData) + ',' + d.width + ',' + d.data.length + ',' + (d.data instanceof Uint8ClampedArray)"
    "true,2,16,true"
    "d.data.set([255, 0, 0, 255, 0, 255, 0, 128]); x.putImageData(d, 3, 4); px(3, 4) + ' ' + px(4, 4) + ' ' + px(3, 5)"
    "255:0:0:255 0:255:0:128 0:0:0:0"
    "var e = new ImageData(new Uint8ClampedArray([1, 2, 3, 255]), 1); x.putImageData(e, 0, 0); px(0, 0)" "1:2:3:255"
    "try { x.getImageData(0, 0, 0, 1); 'no' } catch (err) { err.name }" "IndexSizeError"
    "x.getImageData(-5, -5, 10, 10).data[0]" "0"
    ;; one canvas drawn on another, scaled
    "var s = document.createElement('canvas'); s.width = 4; s.height = 4; var sx = s.getContext('2d'); sx.fillStyle = 'blue'; sx.fillRect(0, 0, 2, 4); clear(); x.drawImage(s, 10, 10); x.drawImage(s, 0, 0, 4, 4, 20, 20, 8, 8); px(10, 10) + ' ' + px(12, 10) + ' ' + px(21, 21) + ' ' + px(26, 21)"
    "0:0:255:255 0:0:0:0 0:0:255:255 0:0:0:0"
    "try { x.drawImage({}, 0, 0); 'no' } catch (err) { err.name }" "TypeError"
    "typeof createImageBitmap + ',' + typeof OffscreenCanvas" "function,function"
    "var o = new OffscreenCanvas(3, 3); var oc = o.getContext('2d'); oc.fillStyle = 'red'; oc.fillRect(0, 0, 3, 3); (oc.canvas === o) + ',' + o.width" "true,3"
    "clear(); x.drawImage(o, 0, 0); px(1, 1)" "255:0:0:255"
    "var b = o.transferToImageBitmap(); clear(); x.drawImage(b, 5, 5); px(6, 6) + ' ' + b.width" "255:0:0:255 3"
    "c.toDataURL().slice(0, 33) + ',' + document.createElement('canvas').toDataURL().slice(0, 33)"
    "data:image/png;base64,iVBORw0KGgo,data:image/png;base64,iVBORw0KGgo"
    "var empty = document.createElement('canvas'); empty.width = 0; empty.toDataURL()" "data:,"))

#-(and clysm (not clysm-native))
(deftest canvas-text
  (js-all +canvas-page+
    "x.font = '20px sans-serif'; var w = x.measureText('Hello').width; w > 30 && w < 70" "true"
    "x.measureText('').width" "0"
    "x.fillText('Hello', 5, 30); var d = x.getImageData(0, 0, 100, 60).data, n = 0; for (var i = 3; i < d.length; i += 4) if (d[i]) n++; n > 50" "true"
    ;; nothing above the glyphs (with a baseline at 30) nor below the descent
    "Array.from(x.getImageData(0, 0, 100, 8).data).some(Boolean)" "false"
    ;; textAlign right ends the text at x
    "clear(); x.font = '20px sans-serif'; x.textAlign = 'right'; x.fillText('Hi', 50, 30); Array.from(x.getImageData(52, 0, 48, 60).data).some(Boolean) + ',' + Array.from(x.getImageData(30, 0, 20, 60).data).some(Boolean)"
    "false,true"
    "var m = x.measureText('Hi'); (m.actualBoundingBoxAscent > 10) + ',' + (m.fontBoundingBoxAscent > m.actualBoundingBoxDescent)" "true,true"))

#-(and clysm (not clysm-native))
(deftest canvas-text-snapshot
  (js-all +canvas-page+
    "x.font='18px sans-serif'; x.textAlign='right'; var m=x.measureText('Map'), ref=x.measureText('Map'); m instanceof TextMetrics && m.width===ref.width"
    "true"
    "function bounds(t){return [t.actualBoundingBoxLeft,t.actualBoundingBoxRight,t.actualBoundingBoxAscent,t.actualBoundingBoxDescent].join(',')} var expected=bounds(ref); x.reset(); x.textBaseline='top'; x.letterSpacing='3px'; bounds(m)===expected && bounds(x.measureText('Map'))!==expected"
    "true"
    ;; Reuse the same coverage at another position with a different paint.
    "clear(); x.font='18px sans-serif'; x.fillStyle='red'; x.fillText('Map',2,22); x.fillStyle='blue'; x.fillText('Map',52,22); var a=x.getImageData(0,0,50,30).data,b=x.getImageData(50,0,50,30).data; a.some(Boolean) && a.every((v,i)=>v===b[i+(i%4===0?2:i%4===2?-2:0)])"
    "true"))

(deftest canvas-blend-modes
  ;; rgba(30, 160, 220, 0.6) over rgba(200, 100, 50, 0.8); Chrome's pixels,
  ;; each channel within 1
  (js-all +canvas-page+
    "function near(a, b) { a = a.split(':'); b = b.split(':'); return a.every(function (v, i) { return Math.abs(v - b[i]) <= 1; }) ? 'ok' : a.join(':'); }
     function blend(op) { clear(); x.fillStyle = 'rgba(200, 100, 50, 0.8)'; x.fillRect(0, 0, 20, 20);
       x.globalCompositeOperation = op; x.fillStyle = 'rgba(30, 160, 220, 0.6)'; x.fillRect(10, 10, 20, 20);
       return px(15, 15) + '/' + px(25, 25) + '/' + px(5, 5); }
     function check(op, want) { var got = blend(op).split('/'), want = want.split('/');
       return got.map(function (g, i) { return near(g, want[i]); }).join('/'); }
     x.globalCompositeOperation = 'multiply'; x.globalCompositeOperation" "multiply"
    "check('multiply', '86:88:69:234/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('screen', '181:158:164:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('overlay', '155:120:91:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('darken', '89:107:72:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('lighten', '177:139:161:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('color-dodge', '191:189:179:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('color-burn', '74:60:55:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('hard-light', '98:128:150:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('soft-light', '161:116:95:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('difference', '161:87:135:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('exclusion', '167:126:141:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('hue', '98:133:149:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('saturation', '188:104:62:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('color', '88:138:160:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"
    "check('luminosity', '179:110:74:235/30:160:220:153/200:100:50:204')" "ok/ok/ok"))

(deftest canvas-filter
  ;; rgb(200, 100, 50) through the filter; Chrome's pixels
  (js-all +canvas-page+
    "function near(a, b, d) { a = a.split(':'); b = b.split(':'); return a.every(function (v, i) { return Math.abs(v - b[i]) <= (d || 1); }) ? 'ok' : a.join(':'); }
     function filtered(f) { clear(); x.filter = f; x.fillStyle = 'rgb(200, 100, 50)'; x.fillRect(10, 10, 20, 20); return px(15, 15); }
     x.filter" "none"
    "x.filter = 'blur(2px)  grayscale(50%)'; x.filter" "blur(2px)  grayscale(50%)"
    "x.filter = 'bogus(1)'; x.filter = ''; x.filter" "blur(2px)  grayscale(50%)"
    "x.save(); x.filter = 'none'; x.restore(); x.filter" "blur(2px)  grayscale(50%)"
    "near(filtered('grayscale(100%)'), '118:118:118:255')" "ok"
    "near(filtered('sepia(1)'), '165:147:114:255')" "ok"
    "near(filtered('invert(1)'), '55:155:205:255')" "ok"
    "near(filtered('brightness(50%)'), '100:50:25:255')" "ok"
    "near(filtered('contrast(200%)'), '255:72:0:255')" "ok"
    "near(filtered('saturate(3)'), '255:65:0:255')" "ok"
    "near(filtered('hue-rotate(90deg)'), '50:146:35:255')" "ok"
    "near(filtered('opacity(0.5)'), '201:100:50:127', 2)" "ok"
    "near(filtered('url(#x) invert(1)'), '55:155:205:255')" "ok"
    ;; blur spreads the edge out
    "filtered('blur(2px)'); var a = px(10, 20).split(':')[3], b = px(9, 20).split(':')[3]; (a > 100 && a < 200) + ',' + (b > 60 && b < a)" "true,true"
    ;; drop-shadow: the shape, and the shadow beside it
    "filtered('drop-shadow(4px 4px 0 blue)'); px(15, 15) + ' ' + px(32, 32) + ' ' + px(9, 20)" "200:100:50:255 0:0:255:255 0:0:0:0"
    "filtered('drop-shadow(rgba(0,0,255,0.5) 4px 4px)'); near(px(32, 32), '0:0:255:128')" "ok"))

(deftest canvas-large
  ;; a canvas larger than 4096 x 4096 has pixels; only what is drawn on is kept
  (js-all "<!doctype html><canvas id=c width=5000 height=5000></canvas>
<script>var x = c.getContext('2d');
function px(px, py) { return Array.from(x.getImageData(px, py, 1, 1).data).join(':'); }</script>"
    "x.fillStyle = 'red'; x.fillRect(4990, 4990, 10, 10); px(4995, 4995) + ' ' + px(10, 10)" "255:0:0:255 0:0:0:0"
    "x.getImageData(4000, 4000, 1000, 1000).data.length" "4000000"
    "c.width = 40000; c.height = 10; x.fillRect(0, 0, 1, 1); px(0, 0)" "0:0:0:0")
  (let ((bitmap (clairn/canvas:make-bitmap 6000 6000))
        (pixels (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(0 0 255 255))))
    (clairn/canvas:put-rgba bitmap pixels 1 1 5999 5999)
    (is-equal 1 (clairn/canvas:bitmap-tile-count bitmap))
    ;; (shown smaller; images need the host's canvas on clysm)
    #-(and clysm (not clysm-native)) (is (clairn/canvas:bitmap-image bitmap))))

#-(and clysm (not clysm-native))
(deftest canvas-text-spacing-and-stroke
  (js-all +canvas-page+
    "x.font = '20px sans-serif'; var w0 = x.measureText('ab c').width; x.letterSpacing" "0px"
    "x.letterSpacing = '10px'; x.letterSpacing + ' ' + Math.round(x.measureText('ab c').width - w0)" "10px 40"
    ;; em: the font size when the text is drawn
    "x.letterSpacing = '1em'; x.font = '10px sans-serif'; var w1 = x.measureText('ab c').width; x.letterSpacing = '0px'; Math.round(w1 - x.measureText('ab c').width)" "40"
    "x.letterSpacing = '1.50px'; x.letterSpacing = '10%'; x.letterSpacing = ' 3px'; x.letterSpacing = '0'; x.letterSpacing" "1.5px"
    "x.font = '20px sans-serif'; x.letterSpacing = '0px'; x.wordSpacing = '7px'; x.wordSpacing + ' ' + Math.round(x.measureText('ab c').width - w0)" "7px 7"
    ;; the letters drawn apart
    "function inked() { return Array.from(x.getImageData(25, 0, 30, 60).data).some(Boolean); } clear(); x.font = '20px sans-serif'; x.fillText('ii', 0, 30); var before = inked(); clear(); x.font = '20px sans-serif'; x.letterSpacing = '30px'; x.fillText('ii', 0, 30); before + ',' + inked()" "false,true"
    ;; strokeText: the outline of an O, its inside empty (Chrome: rows 13-19 and 41-47)
    "clear(); x.font = '40px sans-serif'; x.lineWidth = 4; x.strokeText('O', 10, 45); var cx = 10 + x.measureText('O').width / 2, ys = []; for (var yy = 0; yy < 60; yy++) ys.push(x.getImageData(cx, yy, 1, 1).data[3] > 128 ? 1 : 0); var s = ys.join(''); (s.match(/1+/g) || []).length + ',' + s.slice(25, 35)" "2,0000000000"))

(deftest canvas-png
  ;; the PNG file inflates (chipz) to the filtered rows of the pixels
  (let ((bitmap (clairn/canvas:make-bitmap 3 2)))
    (clairn/canvas:put-rgba bitmap (coerce '(255 0 0 255  255 0 0 255  255 0 0 255
                                             0 0 0 0  0 0 255 128  0 0 255 128)
                                           '(vector (unsigned-byte 8)))
                            3 2 0 0)
    (let* ((png (clairn/canvas:encode-png bitmap))
           (idat (search (map 'vector #'char-code "IDAT") png))
           (length (+ (ash (aref png (- idat 4)) 24) (ash (aref png (- idat 3)) 16)
                      (ash (aref png (- idat 2)) 8) (aref png (- idat 1))))
           (raw (clairn/compress:decompress-octets (subseq png (+ idat 4) (+ idat 4 length)) :zlib)))
      (is-equal '(137 80 78 71) (coerce (subseq png 0 4) 'list))
      ;; Sub filter: each byte less the one four before
      (is-equal '(1 255 0 0 255 0 0 0 0 0 0 0 0  1 0 0 0 0 0 0 255 128 0 0 0 0)
                (coerce raw 'list))
      ;; the CRC of IEND is the well known one
      (is-equal '(#xAE #x42 #x60 #x82) (coerce (subseq png (- (length png) 4)) 'list)))))

(deftest canvas-stroke-and-fill-spans
  (js-all +canvas-page+
    ;; A closed path resumes at its first point even across a fill.
    "x.moveTo(5,5);x.lineTo(35,5);x.lineTo(35,20);x.closePath();x.fill();
     x.lineTo(5,45);x.strokeStyle='blue';x.lineWidth=2;x.stroke();px(5,40)+' '+px(35,40)"
    "0:0:255:255 0:0:0:0"
    ;; The right end is in the third tile. A gap in the middle of a
    ;; fully covered row must remain transparent, even with equal ends.
    "c.width=301;x.fillStyle='#123456';x.rect(1,1,299,30);x.rect(185,5,2,6);
     x.fill('evenodd');[0,1,127,128,185,255,256,299,300].map(i=>px(i,7)).join(' ')"
    "0:0:0:0 18:52:86:255 18:52:86:255 18:52:86:255 0:0:0:0 18:52:86:255 18:52:86:255 18:52:86:255 0:0:0:0"
    ;; Solid colors still respect the clip and global opacity.
    "x.beginPath();x.rect(140,0,120,20);x.clip();x.globalAlpha=0.5;x.fillStyle='red';
     x.fillRect(0,0,301,40);[139,140,259,260].map(i=>px(i,2)).join(' ')"
    "18:52:86:255 137:26:43:255 137:26:43:255 18:52:86:255"
    ;; Empty strokes and fills with copy must clear the destination.
    "clear();x.fillRect(0,0,20,20);x.globalCompositeOperation='copy';x.moveTo(-50,0);x.lineTo(-50,10);x.stroke();px(2,2)"
    "0:0:0:0"
    "x.fillRect(0,0,20,20);x.lineTo(-70,10);x.fill();px(2,2)" "0:0:0:0"))
