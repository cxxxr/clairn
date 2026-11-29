;;;; Tests of <canvas> and its 2D context (src/canvas/, src/script/canvas.lisp):
;;;; what is drawn, read back through getImageData.  Text needs the
;;;; platform's fonts, which the tests on clysm (Node.js) do not have.

(in-package :clairn.script.tests)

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

#-clysm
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

(deftest canvas-png
  ;; the PNG file inflates (chipz) to the filtered rows of the pixels
  (let ((bitmap (clairn.canvas:make-bitmap 3 2)))
    (clairn.canvas:put-rgba bitmap (coerce '(255 0 0 255  255 0 0 255  255 0 0 255
                                             0 0 0 0  0 0 255 128  0 0 255 128)
                                           '(vector (unsigned-byte 8)))
                            3 2 0 0)
    (let* ((png (clairn.canvas:encode-png bitmap))
           (idat (search (map 'vector #'char-code "IDAT") png))
           (length (+ (ash (aref png (- idat 4)) 24) (ash (aref png (- idat 3)) 16)
                      (ash (aref png (- idat 2)) 8) (aref png (- idat 1))))
           (raw (clairn.compress:decompress-octets (subseq png (+ idat 4) (+ idat 4 length)) :zlib)))
      (is-equal '(137 80 78 71) (coerce (subseq png 0 4) 'list))
      ;; Sub filter: each byte less the one four before
      (is-equal '(1 255 0 0 255 0 0 0 0 0 0 0 0  1 0 0 0 0 0 0 255 128 0 0 0 0)
                (coerce raw 'list))
      ;; the CRC of IEND is the well known one
      (is-equal '(#xAE #x42 #x60 #x82) (coerce (subseq png (- (length png) 4)) 'list)))))
