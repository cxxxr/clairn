;;;; Tests of the painting order (stacking contexts) and of transforms: what
;;;; the window shows, and what elementFromPoint finds, which must agree.
;;;; SBCL only (layout needs fonts; the pixels come from the SBCL canvas).

(defpackage :clairn-tests/browser/stacking
  (:use :cl :clairn.test)
  (:import-from :clairn-tests/browser/window #:+view-top+ #:browser-js #:open-test-browser
                                            #:page-pixel)
  (:import-from :clairn/browser)
  (:import-from :clairn/browser/window)
  (:import-from :clairn/css)
  (:import-from :clairn/css/syntax)
  (:import-from :clairn/paint/paint)
  (:import-from :clairn/platform))

(in-package :clairn-tests/browser/stacking)

#-(and clysm (not clysm-native))
(defun page-pixel (browser x y)
  "The color #xRRGGBB that the window shows at X, Y of the page's viewport."
  (let ((canvas (clairn.platform:make-canvas (clairn.browser:browser-width browser)
                                             (clairn.browser:browser-height browser))))
    (clairn.browser::browser-draw browser canvas)
    (logand #xFFFFFF
            (aref (clairn.platform:canvas-pixels canvas)
                  (+ (* (+ y +view-top+)
                        (clairn.platform:canvas-width canvas))
                     x)))))

#-(and clysm (not clysm-native))
(defun element-at (browser x y)
  (browser-js browser (format nil "(document.elementFromPoint(~D, ~D) || {}).id" x y)))

#-(and clysm (not clysm-native))
(deftest z-index-inside-flex-and-float-boxes
  ;; a positioned box with a z-index inside a flex item or a float belongs
  ;; to the stacking context around them: it goes over a later box with a
  ;; lower z-index (the flex item and the float painted it with
  ;; themselves, under the later box: Zenn's search menu, Wikipedia's
  ;; appearance menu)
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='display:flex;height:20px'><div style='position:relative;width:100px'>
 <div id=menu style='position:absolute;z-index:250;top:10px;width:100px;height:100px;background:#f00'></div></div></div>
<div style='float:left;width:100px;height:20px'><div style='position:relative;left:200px'>
 <div id=menu2 style='position:absolute;z-index:5;width:100px;height:100px;background:#0f0'></div></div></div>
<nav id=nav style='clear:both;position:relative;z-index:2;height:100px;background:#00f'></nav>")))
    ;; the nav is at y 40..140
    (is-equal "menu" (element-at browser 50 60))
    (is-equal #xFF0000 (page-pixel browser 50 60))
    (is-equal "menu2" (element-at browser 250 60))
    (is-equal #x00FF00 (page-pixel browser 250 60))
    (is-equal "nav" (element-at browser 150 60))
    (is-equal #x0000FF (page-pixel browser 150 60))))

#-(and clysm (not clysm-native))
(deftest z-index-order-of-stacking-contexts
  ;; opacity makes a stacking context: the z-index inside it does not
  ;; take its box over a later one; a negative z-index goes under the
  ;; background of a positioned parent with z-index auto; a flex item with
  ;; a z-index is ordered by it
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='opacity:0.99;height:0'><div style='position:relative'>
 <div id=inner style='position:absolute;z-index:50;width:100px;height:100px;background:#f00'></div></div></div>
<div id=later style='position:relative;z-index:1;top:20px;height:40px;width:300px;background:#00f'></div>
<div id=parent style='position:relative;top:60px;height:50px;width:100px;background:#0f0'>
 <div id=under style='position:absolute;z-index:-1;left:50px;width:100px;height:50px;background:#f00'></div></div>
<div style='display:flex;margin-top:100px'>
 <div id=item style='z-index:3;width:100px;height:50px;margin-right:-50px;background:#f00'></div>
 <div id=next style='position:relative;z-index:1;width:100px;height:50px;background:#00f'></div></div>")))
    (is-equal "later" (element-at browser 50 30))
    (is-equal #x0000FF (page-pixel browser 50 30))
    (is-equal "inner" (element-at browser 50 10))
    ;; the parent is at y 100..150, over 'inner' (0..100)
    (is-equal "parent" (element-at browser 75 120))
    (is-equal #x00FF00 (page-pixel browser 75 120))
    ;; (under body, which is hit first, as in Chrome)
    (is-equal "" (element-at browser 125 120))
    (is-equal #xFF0000 (page-pixel browser 125 120))
    ;; the flex items are at y 190..240
    (is-equal "item" (element-at browser 75 210))
    (is-equal #xFF0000 (page-pixel browser 75 210))))

#-(and clysm (not clysm-native))
(deftest clipping-of-layers-follows-containing-blocks
  ;; overflow: hidden clips the positioned boxes whose containing block is
  ;; inside it, and not those whose containing block is outside (in
  ;; Chrome too)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=wrap style='position:relative;height:100px'>
<div style='overflow:hidden;height:20px;width:200px'>
 <div id=out style='position:absolute;top:30px;width:100px;height:50px;background:#0f0'></div>
 <div id=rel style='position:relative;z-index:1;left:100px;width:100px;height:50px;background:#f00'></div></div></div>")))
    (is-equal "out" (element-at browser 50 50))
    (is-equal #x00FF00 (page-pixel browser 50 50))
    (is-equal "rel" (element-at browser 150 10))
    (is-equal #xFF0000 (page-pixel browser 150 10))
    ;; (the part of 'rel' that the box clips)
    (is-equal #xFFFFFF (page-pixel browser 150 30))
    (is-equal "wrap" (element-at browser 150 30))))

#-(and clysm (not clysm-native))
(deftest rotated-boxes-are-painted-and-hit-turned
  ;; transform: rotate() and skew() are painted (only the translation and
  ;; the scale were), and elementFromPoint and getBoundingClientRect
  ;; follow them
  (let ((browser (open-test-browser
                  "<body style='margin:0;height:300px'>
<div id=bar style='position:absolute;left:50px;top:100px;width:200px;height:20px;background:#f00;transform:rotate(90deg)'></div>
<div style='position:absolute;left:300px;top:50px;width:200px;height:100px;transform:rotate(15deg)'><div id=inner style='margin:20px;height:40px;background:#00f;transform:rotate(45deg)'></div></div>
<div id=skew style='position:absolute;left:600px;top:50px;width:100px;height:100px;background:#0f0;transform:skewX(-30deg)'></div>")))
    ;; the bar turned about its center 150, 110: x 140..160, y 10..210
    (is-equal "bar" (element-at browser 150 30))
    (is-equal #xFF0000 (page-pixel browser 150 30))
    (is-equal "" (element-at browser 70 110))
    (is-equal #xFFFFFF (page-pixel browser 70 110))
    (is-equal "140 10 20 200"
              (browser-js browser "var r = bar.getBoundingClientRect(); [r.x, r.y, r.width, r.height].map(Math.round).join(' ')"))
    ;; nested: the bounding box of the corners through both (as in Chrome)
    (is-equal "345 11 115 159"
              (browser-js browser "var r = inner.getBoundingClientRect(); [r.x, r.y, r.width, r.height].map(Math.round).join(' ')"))
    ;; skewed about its center: at y 60 the box is at x 623..723
    (is-equal "skew" (element-at browser 715 60))
    (is-equal #x00FF00 (page-pixel browser 715 60))
    (is-equal #xFFFFFF (page-pixel browser 610 60))))

#-(and clysm (not clysm-native))
(deftest clip-rect-of-absolute-boxes
  ;; clip: rect() clips an absolutely positioned box (auto: the edge of
  ;; its border box); a box clipped away is not hit either (skip links
  ;; hidden with rect(1px, 1px, 1px, 1px))
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div id=under style='width:300px;height:200px;background:#00f'></div>
<a id=skip href=#x style='position:absolute;top:0;left:0;width:100px;height:50px;background:#f00;clip:rect(1px,1px,1px,1px)'>skip</a>
<div id=part style='position:absolute;top:100px;left:0;width:100px;height:50px;background:#0f0;clip:rect(0 50px auto auto)'></div>")))
    (is-equal "under" (element-at browser 20 20))
    (is-equal #x0000FF (page-pixel browser 20 20))
    (is-equal "part" (element-at browser 20 120))
    (is-equal #x00FF00 (page-pixel browser 20 120))
    (is-equal "under" (element-at browser 70 120))
    (is-equal #x0000FF (page-pixel browser 70 120))
    (is-equal "rect(1px, 1px, 1px, 1px)"
              (browser-js browser "getComputedStyle(document.getElementById('skip')).clip"))
    (is-equal "rect(0px, 50px, auto, auto) auto"
              (browser-js browser "getComputedStyle(document.getElementById('part')).clip + ' ' + getComputedStyle(document.body).clip"))))

#-(and clysm (not clysm-native))
(deftest flex-and-grid-items-painted-in-order-modified-document-order
  ;; the items of a flex or grid container are painted (and hit) in the
  ;; order of the order property, then tree order: in normal flow, as
  ;; positioned boxes with z-index auto, and in one grid cell
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='display:flex;height:50px'>
 <div id=a style='order:1;width:100px;background:#f00'></div>
 <div id=b style='width:100px;margin-right:-50px;background:#00f'></div></div>
<div style='display:flex;height:50px'>
 <div id=c style='order:1;position:relative;width:100px;background:#f00'></div>
 <div id=d style='position:relative;width:100px;margin-right:-50px;background:#00f'></div></div>
<div style='display:grid;grid-template:50px / 100px'>
 <div id=e style='order:1;grid-area:1/1;background:#f00'></div>
 <div id=f style='grid-area:1/1;background:#00f'></div></div>")))
    ;; b at x 0..100, a at 50..150
    (is-equal "a" (element-at browser 75 25))
    (is-equal #xFF0000 (page-pixel browser 75 25))
    (is-equal "b" (element-at browser 25 25))
    (is-equal "c" (element-at browser 75 75))
    (is-equal #xFF0000 (page-pixel browser 75 75))
    (is-equal "e" (element-at browser 50 125))
    (is-equal #xFF0000 (page-pixel browser 50 125))))

#-(and clysm (not clysm-native))
(deftest mask-image-linear-gradient-masks-the-box
  ;; a gradient mask fades the box and what is in it by the gradient's
  ;; alpha (it did paint the background solid and the content unmasked)
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:200px;height:100px;background:#f00;-webkit-mask-image:linear-gradient(to right, #000 50%, transparent 50%)'>
 <div style='margin-left:100px;width:100px;height:50px;background:#0f0'></div></div>
<div style='width:200px;height:100px;background:#00f;mask-image:linear-gradient(to bottom, #000, transparent)'></div>")))
    (is-equal #xFF0000 (page-pixel browser 50 75))
    ;; the right half is masked away: the child and the background too
    (is-equal #xFFFFFF (page-pixel browser 150 25))
    (is-equal #xFFFFFF (page-pixel browser 150 75))
    ;; the second box fades from blue at the top to white at the bottom
    (is (< (ldb (byte 8 16) (page-pixel browser 50 100)) 8))
    (let ((middle (page-pixel browser 50 150)))
      (is (< #x60 (ldb (byte 8 16) middle) #xA0))
      (is (= #xFF (ldb (byte 8 0) middle))))
    (is (> (ldb (byte 8 16) (page-pixel browser 50 199)) 248))))

#-(and clysm (not clysm-native))
(deftest text-fields-are-drawn-and-sized-as-in-chrome
  ;; a text field with the user agent's border is drawn as Chrome draws
  ;; it: a 1px gray line with round corners (not the 2px inset border);
  ;; an author border or background is painted with CSS.  Its width is
  ;; Chrome's at 16px too (the average character counts unrounded when
  ;; rounding would make it smaller: 207px, not 201px)
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='height:40px'><input id=a style='font-size:16px'></div>
<div style='height:40px'><input id=b style='border-color:#f00'></div>
<div style='height:40px'><input id=c style='background:#ff0'></div>")))
    (is-equal "215 185" (browser-js browser "a.offsetWidth + ' ' + b.offsetWidth"))
    ;; the line, inside it the field's background, the round corner
    (is-equal #x767676 (page-pixel browser 3 0))
    (is-equal #x767676 (page-pixel browser 0 3))
    (is-equal #xFFFFFF (page-pixel browser 3 1))
    (is (> (logand (page-pixel browser 0 0) #xFF) #x80))
    ;; author border: the 2px inset border in its color
    (is (/= #xFFFFFF (page-pixel browser 1 41)))
    (is (/= #x767676 (page-pixel browser 1 41)))
    ;; author background: the inset border (not the thin line) around it
    (is-equal #xFFFF00 (page-pixel browser 5 85))
    (is (/= #xFFFFFF (page-pixel browser 1 81)))))

#-(and clysm (not clysm-native))
(deftest text-fields-in-listed-families-use-the-width-of-zero
  ;; Chrome does not use the average character width of the families in
  ;; its list (Helvetica, Times, ...; the first family named, compared
  ;; case-sensitively): SIZE times the width of "0", without the widest
  ;; character.  The widths are Chrome's.
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<input id=a style='font-size:16px;font-family:Helvetica'>
<input id=b style='font-size:16px;font-family:helvetica'>
<input id=c style='font-size:16px;font-family:Arial, Helvetica'>")))
    (is-equal "186 215 215"
              (browser-js browser "a.offsetWidth + ' ' + b.offsetWidth + ' ' + c.offsetWidth"))))

#-(and clysm (not clysm-native))
(deftest z-index-and-opacity-of-inline-boxes
  ;; an inline box that is positioned or makes a stacking context is a
  ;; layer: its z-index takes it over a later positioned box, a negative
  ;; one under the blocks of its stacking context, and its opacity is
  ;; that of its fragments
  (let ((browser (open-test-browser
                  "<body style='margin:0;font-size:20px;line-height:20px'>
<p style='margin:0'><span id=over style='position:relative;z-index:2;background:#f00;color:#f00'>XXXX</span></p>
<div id=later style='position:relative;z-index:1;margin-top:-10px;height:50px;background:#00f'></div>
<div id=green style='background:#0f0;height:40px'><span id=under style='position:relative;z-index:-1;background:#f00;color:#f00'>XXXX</span></div>
<div style='height:40px'><span id=half style='opacity:0.5;background:#000;color:#000'>XXXX</span> <span id=gone style='opacity:0;background:#f00;color:#f00'>XXXX</span></div>")))
    ;; the span over the later box (y 10..60)
    (is-equal "over" (element-at browser 5 15))
    (is-equal #xFF0000 (page-pixel browser 5 15))
    (is-equal "later" (element-at browser 5 40))
    ;; the green box is at y 60..100: over the span with z-index -1
    (is-equal "green" (element-at browser 5 70))
    (is-equal #x00FF00 (page-pixel browser 5 70))
    ;; y 100..140: half transparent black on white, and nothing
    (is-equal "half" (element-at browser 5 110))
    (let ((red (ash (page-pixel browser 5 110) -16)))
      (is (<= #x70 red #x90)))
    (is-equal "gone" (element-at browser 80 110))
    (is-equal #xFFFFFF (page-pixel browser 80 110))))

#-(and clysm (not clysm-native))
(deftest transforms-in-three-dimensions
  ;; rotateX/rotateY, rotate3d, matrix3d, translateZ with perspective(),
  ;; and the perspective of the containing block: what is drawn (flattened
  ;; to the plane) and getBoundingClientRect (as in Chrome)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><style>
.s { position: absolute; width: 200px; height: 120px }
.c { width: 200px; height: 120px; background: #00f }
</style>
<div class=s style='left:20px;top:20px'><div class=c id=y style='transform:rotateY(60deg)'></div></div>
<div class=s style='left:260px;top:20px;perspective:400px'><div class=c id=p style='transform:rotateY(40deg)'></div></div>
<div class=s style='left:500px;top:20px;perspective:300px;perspective-origin:0 0'><div class=c id=o style='transform:rotateX(30deg)'></div></div>
<div class=s style='left:20px;top:200px'><div class=c id=z style='transform:perspective(500px) translateZ(100px)'></div></div>
<div class=s style='left:260px;top:200px'><div class=c id=r3 style='transform:rotate3d(1, 1, 0, 45deg)'></div></div>
<div class=s style='left:500px;top:200px'><div class=c id=m style='transform:matrix3d(1,0,0,0, 0,1,0,0, 0,0,1,0, 30,10,0,1) rotateZ(10deg)'></div></div>")))
    (flet ((rect (id)
             (browser-js browser
                         (format nil "var r = ~A.getBoundingClientRect(); [r.x, r.y, r.width, r.height].map(Math.round).join(' ')" id))))
      ;; rotateY(60deg) without a perspective: half as wide, about the center
      (is-equal "70 20 100 120" (rect "y"))
      (is-equal #x0000FF (page-pixel browser 75 80))
      (is-equal #xFFFFFF (page-pixel browser 60 80))
      (is-equal "y" (element-at browser 75 80))
      (is-equal "" (element-at browser 60 80))
      ;; the corners seen through the perspective (Chrome: 268.7 8.5 157.3 143)
      (is-equal "269 9 157 143" (rect "p"))
      (is-equal "500 27 222 117" (rect "o"))
      ;; translateZ(100px) in perspective(500px): 5/4 as large
      (is-equal "-5 185 250 150" (rect "z"))
      (is-equal #x0000FF (page-pixel browser 0 190))
      (is-equal "266 194 188 132" (rect "r3"))
      (is-equal "521 194 218 153" (rect "m")))))

#-(and clysm (not clysm-native))
(deftest rotate-and-scale-properties-transform
  ;; the translate, rotate and scale properties, then transform, move
  ;; what is drawn, hit and getBoundingClientRect (as in Chrome); they
  ;; were only given back by getComputedStyle
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0} div{position:absolute;width:100px;height:50px;background:#00f}</style><div id=a style='left:20px;top:20px;rotate:30deg'></div><div id=b style='left:200px;top:20px;scale:1.5 0.5'></div><div id=c style='left:350px;top:20px;translate:20px 10px;rotate:45deg;scale:50%;transform:translateX(30px)'></div><div id=d style='left:20px;top:150px;rotate:y 60deg'></div>")))
    (is-equal "14,-2,112,93 175,33,150,25 404,39,53,53 45,150,50,50"
              (browser-js browser "[a, b, c, d].map(e => { var r = e.getBoundingClientRect(); return [r.x, r.y, r.width, r.height].map(Math.round).join(',') }).join(' ')"))
    (is-equal #x0000FF (page-pixel browser 180 45))
    (is-equal "b" (element-at browser 180 45))
    (is-equal #xFFFFFF (page-pixel browser 200 25))
    (is-equal #x0000FF (page-pixel browser 430 65))
    (is-equal #xFFFFFF (page-pixel browser 30 175))
    (is-equal "d" (element-at browser 50 175))))

#-(and clysm (not clysm-native))
(deftest perspective-draws-a-trapezoid
  ;; seen through a perspective a turned box is a trapezoid (as in
  ;; Chrome), drawn and hit so: not the parallelogram of the flattened
  ;; matrix.  Here the far edge (bottom) is 182px wide at y 27 and the
  ;; near one 222px at y 144
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0}</style><div style='position:absolute;left:500px;top:20px;width:200px;height:120px;perspective:300px;perspective-origin:0 0'><div id=c style='width:200px;height:120px;background:#00f;transform:rotateX(30deg)'></div></div>")))
    (is-equal "500,27,222,117"
              (browser-js browser "var r = c.getBoundingClientRect(); [r.x, r.y, r.width, r.height].map(Math.round).join(',')"))
    (is-equal #xFFFFFF (page-pixel browser 705 40))
    (is-equal "HTML" (browser-js browser "document.elementFromPoint(705, 40).tagName"))
    (is-equal #x0000FF (page-pixel browser 712 135))
    (is-equal "c" (element-at browser 712 135))
    (is-equal #x0000FF (page-pixel browser 678 32))))

#-(and clysm (not clysm-native))
(deftest preserve-3d-orders-faces-by-depth
  ;; in a 3D space (preserve-3d) the faces are painted and hit from the
  ;; back to the front, not in tree order: the front of a cube is over
  ;; its back; two planes that cross are cut where they meet; a face
  ;; behind the plane of the box that preserves 3D is under its
  ;; background (as in Chrome)
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0}.s{position:absolute;width:160px;height:160px;perspective:600px}.c{position:relative;width:160px;height:160px;transform-style:preserve-3d}.f{position:absolute;left:0;top:0;width:160px;height:160px}.p{position:absolute;left:20px;top:20px;width:120px;height:120px}</style>
<div class=s style='left:40px;top:40px'><div class=c style='transform:rotateX(-25deg) rotateY(35deg)'><div id=fr class=f style='background:#f00;transform:translateZ(80px)'></div><div id=bk class=f style='background:#00f;transform:rotateY(180deg) translateZ(80px)'></div></div></div>
<div class=s style='left:300px;top:40px'><div class=c><div id=p1 class=p style='background:#f00;transform:rotateY(40deg)'></div><div id=p2 class=p style='background:#00f;transform:rotateY(-40deg)'></div></div></div>
<div class=s style='left:40px;top:300px'><div id=bg class=c style='background:#0f0;transform:rotateY(30deg)'><div id=in class=p style='background:#f00;transform:translateZ(-40px)'></div></div></div>")))
    (is-equal #xFF0000 (page-pixel browser 170 150))
    (is-equal "fr" (element-at browser 170 150))
    (is-equal #xFF0000 (page-pixel browser 350 120))
    (is-equal "p1" (element-at browser 350 120))
    (is-equal #x0000FF (page-pixel browser 405 120))
    (is-equal "p2" (element-at browser 405 120))
    (is-equal #x00FF00 (page-pixel browser 120 380))
    (is-equal "bg" (element-at browser 120 380))))

#-(and clysm (not clysm-native))
(deftest preserve-3d-orders-nested-spaces-together
  ;; the faces in the 3D space of a box that preserves 3D in another's
  ;; are ordered with those of the outer space: a face in front of a
  ;; sibling of its group is over it; two planes that cross along a
  ;; slanting line are cut there (as in Chrome)
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0}.s{position:absolute;top:20px;width:200px;height:200px;perspective:700px}.c{position:relative;width:200px;height:200px;transform-style:preserve-3d}.g{position:absolute;left:0;top:0;width:200px;height:200px;transform-style:preserve-3d;transform:translateZ(0)}.p{position:absolute;left:30px;top:30px;width:140px;height:140px}</style>
<div class=s style='left:20px'><div class=c style='transform:rotateY(20deg)'><div class=g><div id=a class=p style='background:#f00;transform:translateZ(20px)'></div></div><div id=b class=p style='background:#00f'></div></div></div>
<div class=s style='left:300px'><div class=c><div id=p1 class=p style='background:#f00;transform:rotate3d(1,1,0,40deg)'></div><div id=p2 class=p style='background:#00f;transform:rotate3d(1,-1,0,40deg)'></div></div></div>")))
    (is-equal #xFF0000 (page-pixel browser 120 120))
    (is-equal "a" (element-at browser 120 120))
    (is-equal #xFF0000 (page-pixel browser 360 90))
    (is-equal "p1" (element-at browser 360 90))
    (is-equal #x0000FF (page-pixel browser 440 90))
    (is-equal "p2" (element-at browser 440 90))))

#-(and clysm (not clysm-native))
(deftest preserve-3d-flips-a-card
  ;; transform-style: preserve-3d keeps the faces of a card in its 3D
  ;; space: turned with the card (rotateY(180deg)) the front shows its
  ;; back and is hidden (backface-visibility), the back (turned again)
  ;; faces us; a third value of transform-origin is its z (as in Chrome)
  (let ((browser (open-test-browser
                  "<!doctype html><style>body{margin:0}.s{position:absolute;top:20px;width:200px;height:120px;perspective:600px}.c{position:relative;width:200px;height:120px;transform-style:preserve-3d}.f{position:absolute;left:0;top:0;width:200px;height:120px;backface-visibility:hidden}.b{background:#f00;transform:rotateY(180deg)}</style>
<div class=s style='left:20px'><div class=c style='transform:rotateY(180deg)'><div id=fa class=f style='background:#00f'></div><div id=ba class='f b'></div></div></div>
<div class=s style='left:300px'><div class=c style='transform:rotateY(30deg)'><div id=fb class=f style='background:#00f'></div><div id=bb class='f b'></div></div></div>
<div id=o style='position:absolute;left:600px;top:20px;width:200px;height:120px;transform-origin:50% 50% -80px'></div>")))
    (is-equal #xFF0000 (page-pixel browser 120 80))
    (is-equal "ba" (element-at browser 120 80))
    (is-equal #x0000FF (page-pixel browser 400 80))
    (is-equal "fb" (element-at browser 400 80))
    (is-equal "100px 60px -80px"
              (browser-js browser "getComputedStyle(o).transformOrigin"))))

#-(and clysm (not clysm-native))
(deftest backface-visibility-hides-turned-boxes
  ;; a box turned around (rotateY(180deg)) shows its back, mirrored;
  ;; with backface-visibility: hidden it is neither drawn nor hit
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div id=under style='position:absolute;left:0;top:0;width:400px;height:100px;background:#0f0'></div>
<div id=hidden style='position:absolute;left:0;top:0;width:200px;height:100px;background:#f00;transform:rotateY(180deg);backface-visibility:hidden'></div>
<div id=shown style='position:absolute;left:200px;top:0;width:200px;height:100px;background:#00f;transform:rotateY(180deg)'></div>
<div id=front style='position:absolute;left:0;top:150px;width:200px;height:50px;background:#00f;transform:scaleX(-1);backface-visibility:hidden'></div>")))
    (is-equal #x00FF00 (page-pixel browser 100 50))
    (is-equal "under" (element-at browser 100 50))
    (is-equal #x0000FF (page-pixel browser 300 50))
    (is-equal "shown" (element-at browser 300 50))
    ;; a mirror is not a back
    (is-equal #x0000FF (page-pixel browser 100 175))))

#-(and clysm (not clysm-native))
(deftest rotated-text-stays-sharp
  ;; the SBCL canvas draws a rotated group at twice its size and averages
  ;; four points per pixel: sampled at its own size, rotated text came out
  ;; blurred (half as many dark pixels as Chrome's)
  (let* ((browser (open-test-browser
                   "<body style='margin:0;font:16px sans-serif'>
<div style='position:absolute;left:20px;top:20px;width:360px'>The quick brown fox jumps over the lazy dog</div>
<div style='position:absolute;left:20px;top:100px;width:360px;transform:rotate(8deg)'>The quick brown fox jumps over the lazy dog</div>"))
         (canvas (clairn.platform:make-canvas (clairn.browser:browser-width browser)
                                              (clairn.browser:browser-height browser)))
         (pixels (progn (clairn.browser::browser-draw browser canvas)
                        (clairn.platform:canvas-pixels canvas)))
         (width (clairn.platform:canvas-width canvas)))
    (flet ((dark (y0 y1)
             ;; pixels with a green below 64 in the rows Y0..Y1 of the page
             (let ((n 0))
               (loop for y from y0 below y1
                     do (loop for x from 0 below 420
                              do (when (< (ldb (byte 8 8)
                                               (aref pixels (+ (* (+ y +view-top+)
                                                                  width)
                                                               x)))
                                          64)
                                   (incf n))))
               n)))
      (let ((straight (dark 0 80)) (rotated (dark 80 220)))
        (is (plusp straight))
        ;; (Chrome: about as many; blurred: about half)
        (is (> rotated (* 0.8 straight)))))))

#-(and clysm (not clysm-native))
(deftest mask-image-radial-gradient-masks-the-box
  ;; a radial mask keeps the middle of the box and its content, and masks
  ;; away the corners (it was not applied at all)
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:200px;height:100px;background:#f00;mask-image:radial-gradient(circle 40px at 100px 50px, #000 39px, transparent 41px)'>
 <div style='width:200px;height:100px;background:#0f0'></div></div>
<div style='width:200px;height:100px;background:#00f;mask-image:radial-gradient(closest-side, #000 99%, transparent)'></div>")))
    (is-equal #x00FF00 (page-pixel browser 100 50))
    (is-equal #x00FF00 (page-pixel browser 130 50))
    (is-equal #xFFFFFF (page-pixel browser 145 50))
    (is-equal #xFFFFFF (page-pixel browser 5 5))
    ;; an ellipse of the closest sides: 100 x 50 px radii
    (is-equal #x0000FF (page-pixel browser 100 150))
    (is-equal #x0000FF (page-pixel browser 10 150))
    (is-equal #xFFFFFF (page-pixel browser 195 105))
    (is-equal #xFFFFFF (page-pixel browser 10 110))))

#-(and clysm (not clysm-native))
(deftest mask-size-and-mask-position-place-a-gradient-mask
  ;; a 50 x 50 gradient tile at the right, not repeated: only it shows
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:200px;height:100px;background:#f00;mask:linear-gradient(#000, #000) right top / 50px 50px no-repeat'>
 <div style='height:100px;background:#0f0'></div></div>
<div style='width:200px;height:100px;background:#00f;mask-image:linear-gradient(to right, #000 50%, transparent 50%);mask-size:20px 100%'></div>")))
    (is-equal #x00FF00 (page-pixel browser 175 25))
    (is-equal #xFFFFFF (page-pixel browser 140 25))
    (is-equal #xFFFFFF (page-pixel browser 175 75))
    ;; repeated 20 px tiles: stripes
    (is-equal #x0000FF (page-pixel browser 5 150))
    (is-equal #xFFFFFF (page-pixel browser 15 150))
    (is-equal #x0000FF (page-pixel browser 45 150))
    (is-equal #xFFFFFF (page-pixel browser 55 150))))

#-(and clysm (not clysm-native))
(deftest mask-layers-are-composited
  ;; subtract: the top layer without where the bottom one is; intersect;
  ;; luminance (white: opaque, black: transparent); content-box clip
  (let ((browser (open-test-browser
                  "<body style='margin:0'><style>div { width:100px; height:50px; background:#f00 }</style>
<div style='mask: linear-gradient(#000, #000) subtract, linear-gradient(#000, #000) 0 0 / 50% 100% no-repeat'></div>
<div style='mask: linear-gradient(#000, #000) 0 0 / 50% 100% no-repeat, linear-gradient(#000, #000) 0 0 / 100% 50% no-repeat; mask-composite: intersect'></div>
<div style='mask: linear-gradient(90deg, #fff 50%, #000 50%) luminance'></div>
<div style='padding:0 10px; width:80px; mask: linear-gradient(#000, #000) content-box'></div>")))
    (is-equal #xFFFFFF (page-pixel browser 25 25))
    (is-equal #xFF0000 (page-pixel browser 75 25))
    (is-equal #xFF0000 (page-pixel browser 25 60))
    (is-equal #xFFFFFF (page-pixel browser 25 90))
    (is-equal #xFFFFFF (page-pixel browser 75 60))
    (is-equal #xFF0000 (page-pixel browser 25 125))
    (is-equal #xFFFFFF (page-pixel browser 75 125))
    (is-equal #xFFFFFF (page-pixel browser 5 175))
    (is-equal #xFF0000 (page-pixel browser 50 175))))

#-(and clysm (not clysm-native))
(deftest svg-mask-element-as-a-css-mask
  ;; mask: url(#id) of an SVG <mask>: its content in px from the corner of
  ;; the border box (luminance), in fractions of it (objectBoundingBox),
  ;; mask-type: alpha; a missing <mask>: no mask
  (let ((browser (open-test-browser
                  "<body style='margin:0'><style>div { width:100px; height:50px; background:#f00 }</style>
<svg width=0 height=0 style='position:absolute'>
<mask id=m1><rect width=50 height=50 fill=white /></mask>
<mask id=m2 maskContentUnits=objectBoundingBox><rect x=.5 width=.5 height=1 fill=white /></mask>
<mask id=m3 style='mask-type:alpha'><rect width=50 height=50 fill=black /></mask>
</svg>
<div style='mask:url(#m1)'></div><div style='mask:url(#m2)'></div><div style='mask:url(#m3)'></div><div style='mask:url(#none)'></div>")))
    (is-equal #xFF0000 (page-pixel browser 25 25))
    (is-equal #xFFFFFF (page-pixel browser 75 25))
    (is-equal #xFFFFFF (page-pixel browser 25 75))
    (is-equal #xFF0000 (page-pixel browser 75 75))
    (is-equal #xFF0000 (page-pixel browser 25 125))
    (is-equal #xFFFFFF (page-pixel browser 75 125))
    (is-equal #xFF0000 (page-pixel browser 75 175))))

#-(and clysm (not clysm-native))
(deftest mask-on-an-inline-box
  ;; the fragments are masked side by side: the second line's is in the
  ;; transparent part of the gradient
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div style='width:80px;font:20px/20px monospace'><span style='background:#f00;color:#f00;mask:linear-gradient(90deg, #000 50%, transparent 50%)'>xxxxxx xxxxxx</span></div>")))
    (is-equal #xFF0000 (page-pixel browser 10 10))
    (is-equal #xFFFFFF (page-pixel browser 10 30))))

#-(and clysm (not clysm-native))
(deftest mask-image-url-masks-the-content-too
  ;; an image mask keeps the box and its content where the image is
  ;; opaque (it masked only the background)
  (let ((browser (open-test-browser
                  "<style>#m { width:100px; height:100px; background:#f00;
mask: url(\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='10' height='10'><rect width='5' height='10'/></svg>\") no-repeat 0 0 / 100px 100px }</style>
<body style='margin:0'><div id=m><div style='height:50px;background:#0f0'></div></div>")))
    (is-equal #x00FF00 (page-pixel browser 25 25))
    (is-equal #xFF0000 (page-pixel browser 25 75))
    (is-equal #xFFFFFF (page-pixel browser 75 25))
    (is-equal #xFFFFFF (page-pixel browser 75 75))))

#-(and clysm (not clysm-native))
(deftest mask-image-url-in-a-shadow-tree
  ;; the images that the style sheets of a shadow tree refer to are
  ;; loaded (MDN's Theme and Filter icons: only the document's were)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=host><template shadowrootmode=open><style>
.m { width:100px; height:100px; background:#f00;
mask: url(\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='10' height='10'><rect width='5' height='10'/></svg>\") no-repeat 0 0 / 100px 100px }</style><div class=m></div></template></div>")))
    (is-equal #xFF0000 (page-pixel browser 25 50))
    (is-equal #xFFFFFF (page-pixel browser 75 50))))

#-(and clysm (not clysm-native))
(deftest gradient-to-transparent-keeps-its-color
  ;; gradients interpolate premultiplied colors: white to transparent
  ;; (transparent black) stays white over white (MDN's sidebar header
  ;; showed a gray band); a transparent stop between two colors fades
  ;; each of them
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='height:100px;background:linear-gradient(#fff, #0000)'></div>
<div style='width:200px;height:20px;background:linear-gradient(to right, red, transparent, blue)'></div>")))
    (is-equal #xFFFFFF (page-pixel browser 10 50))
    (is-equal #xFFFFFF (page-pixel browser 10 90))
    (let ((left (page-pixel browser 50 110)) (right (page-pixel browser 150 110)))
      (is-equal #xFF (ldb (byte 8 16) left))
      (is (= (ldb (byte 8 8) left) (ldb (byte 8 0) left)))
      (is-equal #xFF (ldb (byte 8 0) right))
      (is (= (ldb (byte 8 8) right) (ldb (byte 8 16) right))))))

#-(and clysm (not clysm-native))
(deftest scrollbar-gutter-on-the-root-narrows-the-page
  ;; scrollbar-gutter: stable on the root keeps 15px for the scrollbar
  ;; (Chrome keeps it with hidden scrollbars too: MDN's text wrapped
  ;; otherwise), on both sides with both-edges, 10px for a thin
  ;; scrollbar; viewport units stay the window's
  (flet ((rects (root-style)
           (browser-js (open-test-browser
                        (format nil "<html style='~A'><body style='margin:0'>
<div id=b style='height:10px'></div><div id=v style='width:100vw;height:10px'></div>
<div id=f style='position:fixed;left:0;right:0;top:0;height:5px'></div>" root-style))
                       "[b, v, f].map(e => { const r = e.getBoundingClientRect(); return r.left + ':' + r.width }).join(' ') + ' ' + getComputedStyle(document.documentElement).scrollbarGutter")))
    (is-equal "0:800 0:800 0:800 auto" (rects ""))
    (is-equal "0:785 0:800 0:785 stable" (rects "scrollbar-gutter: stable"))
    (is-equal "15:770 15:800 15:770 stable both-edges"
              (rects "scrollbar-gutter: both-edges stable"))
    (is-equal "0:790 0:800 0:790 stable" (rects "scrollbar-gutter: stable; scrollbar-width: thin"))))

(deftest radial-gradient-shape-and-geometry
  (flet ((args (text)
           (clairn.css:gradient-args
            (clairn.css:parse-image
             (first (clairn/css/syntax::parse-component-values
                     (clairn/css/syntax::tokenize
                      (concatenate 'string "radial-gradient(" text ", red, blue)"))))))))
    (is-equal (list 100d0 50d0 (* 100 (sqrt 2d0)) (* 50 (sqrt 2d0)))
              (clairn/paint/paint::radial-gradient-geometry (args "ellipse") 200d0 100d0))
    (is-equal '(0d0 0d0 30d0 30d0)
              (clairn/paint/paint::radial-gradient-geometry (args "circle 30px at 0 0") 200d0 100d0))
    (is-equal '(50d0 50d0 50d0 50d0)
              (clairn/paint/paint::radial-gradient-geometry (args "circle closest-side at 50px 50%")
                                                      200d0 100d0))
    (is-equal '(100d0 50d0 50d0 25d0)
              (clairn/paint/paint::radial-gradient-geometry (args "25% 25%") 200d0 100d0))))

#-(and clysm (not clysm-native))
(deftest radial-and-conic-gradient-backgrounds-are-painted
  ;; only linear gradients were painted: a radial one is red in the middle
  ;; and blue at the corners; a conic one turns from the top clockwise
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:200px;height:100px;background:radial-gradient(circle 40px, #f00 39px, #00f 41px)'></div>
<div style='width:200px;height:100px;background:conic-gradient(#f00 0 25%, #0f0 0 50%, #00f 0 75%, #ff0 0)'></div>
<div style='width:200px;height:100px;background:conic-gradient(from 90deg at 0 0, #f00 0 25%, #0f0 0)'></div>")))
    (is-equal #xFF0000 (page-pixel browser 100 50))
    (is-equal #xFF0000 (page-pixel browser 130 50))
    (is-equal #x0000FF (page-pixel browser 150 50))
    (is-equal #x0000FF (page-pixel browser 5 5))
    (is-equal #xFF0000 (page-pixel browser 150 125))
    (is-equal #x00FF00 (page-pixel browser 150 175))
    (is-equal #x0000FF (page-pixel browser 50 175))
    (is-equal #xFFFF00 (page-pixel browser 50 125))
    ;; from the right of the corner, a quarter turn down to the bottom
    (is-equal #xFF0000 (page-pixel browser 150 205))
    (is-equal #xFF0000 (page-pixel browser 5 290))))

#-(and clysm (not clysm-native))
(deftest repeating-gradients-repeat-their-stops
  ;; the last color went on after the stops of a repeating gradient
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:200px;height:100px;background:repeating-linear-gradient(to right, #f00 0 10px, #00f 10px 20px)'></div>
<div style='width:200px;height:100px;background:repeating-radial-gradient(circle at 0 0, #f00 0 10px, #00f 10px 20px)'></div>
<div style='width:200px;height:100px;background:#0f0;mask-image:repeating-linear-gradient(to right, #000 0 10px, transparent 10px 20px)'></div>
<div style='width:200px;height:100px;background:#0f0;mask-image:conic-gradient(#000 0 50%, transparent 0)'></div>")))
    (is-equal #xFF0000 (page-pixel browser 5 50))
    (is-equal #x0000FF (page-pixel browser 15 50))
    (is-equal #xFF0000 (page-pixel browser 165 50))
    (is-equal #x0000FF (page-pixel browser 195 50))
    (is-equal #xFF0000 (page-pixel browser 45 100))
    (is-equal #x0000FF (page-pixel browser 55 100))
    (is-equal #xFF0000 (page-pixel browser 185 100))
    (is-equal #x00FF00 (page-pixel browser 165 250))
    (is-equal #xFFFFFF (page-pixel browser 175 250))
    ;; a conic mask: the right half
    (is-equal #x00FF00 (page-pixel browser 150 350))
    (is-equal #xFFFFFF (page-pixel browser 50 350))))

#-(and clysm (not clysm-native))
(deftest background-repeat-space-and-round
  ;; space and round were painted as repeat
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:100px;height:20px;background:linear-gradient(#f00,#f00) 0 0 / 30px 20px space'></div>
<div style='width:100px;height:20px;background:linear-gradient(to right, #f00 50%, #00f 50%) 0 0 / 30px 20px round'></div>
<div style='width:100px;height:20px;background:#0f0;mask:linear-gradient(#000,#000) 0 0 / 30px 20px space'></div>
<div style='width:100px;height:20px;background:linear-gradient(#f00,#f00) 50% 0 / 60px 20px space'></div>")))
    ;; three tiles with 5px between them
    (is-equal #xFF0000 (page-pixel browser 2 10))
    (is-equal #xFFFFFF (page-pixel browser 32 10))
    (is-equal #xFF0000 (page-pixel browser 36 10))
    (is-equal #xFFFFFF (page-pixel browser 67 10))
    (is-equal #xFF0000 (page-pixel browser 98 10))
    ;; three tiles 33.3px wide
    (is-equal #x0000FF (page-pixel browser 31 30))
    (is-equal #xFF0000 (page-pixel browser 35 30))
    (is-equal #x0000FF (page-pixel browser 98 30))
    (is-equal #x00FF00 (page-pixel browser 36 50))
    (is-equal #xFFFFFF (page-pixel browser 32 50))
    ;; one tile that fits: placed by background-position
    (is-equal #xFFFFFF (page-pixel browser 15 70))
    (is-equal #xFF0000 (page-pixel browser 25 70))
    (is-equal #xFFFFFF (page-pixel browser 85 70))))

#-(and clysm (not clysm-native))
(deftest gradient-color-interpolation
  ;; gradients were mixed in sRGB without premultiplying, and color hints
  ;; and "in <color space>" were not read
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:100px;height:20px;background:linear-gradient(to right, red, 20%, blue)'></div>
<div style='width:360px;height:20px;background:linear-gradient(to right in oklch, red, blue)'></div>
<div style='width:100px;height:20px;background:linear-gradient(to right, red, transparent)'></div>
<div style='width:100px;height:20px;background:#0f0;background-image:linear-gradient(to right, red 30deg, blue)'></div>")))
    (flet ((near (expected x y)
             ;; each channel within 4 of EXPECTED (from Chrome)
             (let ((actual (page-pixel browser x y)))
               (is (loop for shift in '(16 8 0)
                         always (<= (abs (- (ldb (byte 8 shift) expected)
                                            (ldb (byte 8 shift) actual)))
                                    4))))))
      ;; half way at the hint
      (near #x800080 20 10)
      (near #xBC00BF 180 30)
      ;; transparent is red with alpha 0 when premultiplied
      (near #xFF8080 50 50)
      ;; an angle is not a stop position of a linear gradient
      (is-equal #x00FF00 (page-pixel browser 50 70)))))

#-(and clysm (not clysm-native))
(deftest svg-backgrounds-are-rasterized-at-the-drawn-size
  ;; an SVG of 2 x 2 px drawn at 100 x 100 was scaled up and blurred
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<style>
div { width: 100px; height: 100px }
#a { background: url(\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='2' height='2'><rect x='1' width='1' height='2' fill='red'/></svg>\") 0 0 / 100px 100px }
#b { background: #00f; mask: url(\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='2' height='2'><rect x='1' width='1' height='2'/></svg>\") 0 0 / 100px 100px }
</style><div id=a></div><div id=b></div>")))
    (is-equal #xFFFFFF (page-pixel browser 40 50))
    (is-equal #xFF0000 (page-pixel browser 60 50))
    (is-equal #xFFFFFF (page-pixel browser 40 150))
    (is-equal #x0000FF (page-pixel browser 60 150))))

#-(and clysm (not clysm-native))
(deftest svg-images-are-rasterized-at-the-drawn-size
  ;; as Chrome (#180): an SVG file of 2 x 2 px drawn at 100 x 100 is
  ;; rasterized at that size, not scaled up and blurred: in an img with a
  ;; size, one drawn piece by piece (a <style>, a nested <svg>), and one
  ;; that an <image> of an inline <svg> shows
  (let ((browser (open-test-browser
                  "<body style='margin:0'><style>img, svg { display: block }</style>
<img width=100 height=100 src=\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='2' height='2'><rect x='1' width='1' height='2' fill='red'/></svg>\">
<img width=100 height=100 src=\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='2' height='2'><style>rect { fill: blue }</style><rect x='1' width='1' height='2'/></svg>\">
<img width=100 height=100 src=\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='2' height='2'><svg x='1' width='1' height='2'><rect width='5' height='5' fill='lime'/></svg></svg>\">
<svg width=100 height=100><image width=100 height=100 href=\"data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' width='2' height='2'><rect x='1' width='1' height='2' fill='red'/></svg>\"/></svg>")))
    (loop for y from 50 by 100
          for color in '(#xFF0000 #x0000FF #x00FF00 #xFF0000)
          do (is-equal #xFFFFFF (page-pixel browser 45 y))
             (is-equal color (page-pixel browser 55 y)))))

#-(and clysm (not clysm-native))
(deftest gradient-backgrounds-are-tiled-by-background-size
  ;; a gradient filled the whole box whatever its background-size
  (let ((browser (open-test-browser
                  "<body style='margin:0'>
<div style='width:200px;height:100px;background:radial-gradient(circle, #f00 5px, #00f 6px) 0 0 / 20px 20px'></div>
<div style='width:200px;height:100px;background:#0f0 linear-gradient(#f00, #f00) right bottom / 50px 50px no-repeat'></div>")))
    (is-equal #xFF0000 (page-pixel browser 10 10))
    (is-equal #xFF0000 (page-pixel browser 170 90))
    (is-equal #x0000FF (page-pixel browser 20 20))
    (is-equal #xFF0000 (page-pixel browser 175 175))
    (is-equal #x00FF00 (page-pixel browser 125 175))
    (is-equal #x00FF00 (page-pixel browser 175 125))))

(deftest conic-gradient-arguments
  (flet ((args (text)
           (clairn.css:gradient-args
            (clairn.css:parse-image
             (first (clairn/css/syntax::parse-component-values
                     (clairn/css/syntax::tokenize
                      (concatenate 'string "conic-gradient(" text "red, blue)"))))))))
    (is-equal 0d0 (first (args "")))
    (is-equal 45d0 (first (args "from 45deg, ")))
    (is-equal 90d0 (first (args "from 0.25turn at 10px 20%, ")))
    (is-equal 10 (car (second (args "from 0.25turn at 10px 20%, "))))))

#-(and clysm (not clysm-native))
(deftest scrollbar-gutter-on-elements
  ;; on a scroll container the gutter is between the border and the
  ;; padding (#173): a content-box width loses it, a shrink-to-fit width
  ;; gains it; clientWidth, scrollWidth and the computed padding leave
  ;; it out, clientLeft counts a left gutter (rtl); an absolute child's
  ;; containing block leaves it out; visible boxes keep no gutter
  (let ((browser (open-test-browser
                  "<style>.o{width:200px;height:60px;border:3px solid;padding:5px;overflow:auto;scrollbar-gutter:stable;position:relative}</style>
<body style='margin:0'>
<div class=o id=a><div style='width:400px;height:5px'></div></div>
<div class=o id=b style='scrollbar-gutter:stable both-edges'></div>
<div class=o id=c style='overflow:visible'></div>
<div class=o id=d style='width:auto;display:inline-block'><div style='width:50px'></div></div>
<div class=o id=e style='direction:rtl'><div id=r style='position:absolute;left:0;width:30px;height:5px'></div></div>")))
    (is-equal "a:195,3,410,216,5px b:180,18,180,216,5px c:210,3,210,216,5px d:60,3,60,81,5px e:195,18,195,216,5px r:18"
              (browser-js browser "[a, b, c, d, e].map(e => e.id + ':' + [e.clientWidth, e.clientLeft, e.scrollWidth, e.offsetWidth, getComputedStyle(e).paddingRight].join(',')).join(' ') + ' r:' + r.getBoundingClientRect().left"))))

#-(and clysm (not clysm-native))
(deftest scroll-extent-of-absolute-children
  ;; the end padding is added to the in-flow content only, not to an
  ;; absolutely positioned box (#194)
  (let ((browser (open-test-browser
                  "<style>.o{width:200px;height:60px;padding:5px;border:3px solid;overflow:auto;position:relative}</style>
<body style='margin:0'>
<div class=o id=a><div style='position:absolute;right:0;width:30px;height:5px'></div></div>
<div class=o id=b style='scrollbar-gutter:stable'><div style='position:absolute;right:0;width:30px;height:5px'></div></div>
<div class=o id=c><div style='position:absolute;left:250px;top:100px;width:30px;height:5px'></div><div style='width:240px;height:10px'></div></div>
<div class=o id=d><div><div style='position:absolute;left:250px;top:100px;width:30px;height:5px'><div style='width:300px;height:1px'></div></div></div></div>")))
    (is-equal "a:210/70 b:195/70 c:280/105 d:550/105"
              (browser-js browser "[a, b, c, d].map(e => e.id + ':' + e.scrollWidth + '/' + e.scrollHeight).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest computed-size-of-border-box
  ;; getComputedStyle's width and height of a border-box element are of
  ;; its border box (#192)
  (let ((browser (open-test-browser
                  "<body style='margin:0;width:400px'>
<div id=e style='box-sizing:border-box;height:30px;width:50px;padding:3px;border:2px solid'>x</div>
<div id=g style='box-sizing:border-box;width:50%;padding:3px;line-height:20px'>x</div>
<div id=h style='box-sizing:border-box;height:30px;width:4px;padding:3px'>x</div>
<div id=c style='height:30px;width:50px;padding:3px'>x</div>")))
    (is-equal "50px,30px 200px,26px 6px,30px 50px,30px"
              (browser-js browser "[e, g, h, c].map(e => getComputedStyle(e).width + ',' + getComputedStyle(e).height).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest part-hover
  ;; ::part(name):hover applies when the pointer is over the part (#193)
  (let ((browser (open-test-browser
                  "<style>#h::part(b):hover { color: rgb(0, 128, 0) }</style>
<body style='margin:0'><div id=h></div>
<script>h.attachShadow({mode: 'open'}).innerHTML = '<div part=b style=\"height:50px\">b</div><div part=b style=\"height:50px\">c</div>';</script>")))
    (clairn.browser:browser-event browser (list :mouse-move 10 (+ 20 +view-top+)))
    (clairn/browser/window::apply-pending-hover browser)
    (is-equal "rgb(0, 128, 0) rgb(0, 0, 0)"
              (browser-js browser "[...h.shadowRoot.children].map(e => getComputedStyle(e).color).join(' ')"))))

#-(and clysm (not clysm-native))
(deftest shadow-hover-host
  ;; the pointer over the shadow tree makes the host :hover (the flat tree),
  ;; over a slotted child the slot and its ancestors too; ::part():hover::after (#199, #197)
  (let ((browser (open-test-browser
                  "<style>#h:hover { color: rgb(0, 128, 0) } #h::part(a):hover::after { content: 'H' }</style>
<body style='margin:0'><div id=h><span slot=s>light</span></div>
<script>h.attachShadow({mode: 'open'}).innerHTML = '<div id=a part=a style=\"height:50px\">b</div><div id=b><slot name=s></slot></div>';</script>")))
    (clairn.browser:browser-event browser (list :mouse-move 10 (+ 20 +view-top+)))
    (clairn/browser/window::apply-pending-hover browser)
    (is-equal "true,true,false,rgb(0, 128, 0),\"H\""
              (browser-js browser "var r = h.shadowRoot; [h.matches(':hover'), r.getElementById('a').matches(':hover'), r.getElementById('b').matches(':hover'), getComputedStyle(h).color, getComputedStyle(r.getElementById('a'), '::after').content].join()"))
    (clairn.browser:browser-event browser (list :mouse-move 10 (+ 60 +view-top+)))
    (clairn/browser/window::apply-pending-hover browser)
    (is-equal "true,false,true,true"
              (browser-js browser "var r = h.shadowRoot; [h.matches(':hover'), r.getElementById('a').matches(':hover'), r.getElementById('b').matches(':hover'), h.firstChild.matches(':hover')].join()"))))

#-(and clysm (not clysm-native))
(deftest nested-inline-backgrounds
  ;; the background of an inline box shows over that of the inline box
  ;; around it (the line lists the inner box first)
  (let ((browser (open-test-browser
                  "<body style='margin:0;font:20px sans-serif'><span style='background:#ff0000'>aaaa <b style='background:#0000ff'>MMMMMMMM</b> cccc</span>")))
    (let ((x (parse-integer (browser-js browser "(function(){var r=document.querySelector('b').getBoundingClientRect();return Math.round(r.left+r.width/2)})()")))
          (y (parse-integer (browser-js browser "(function(){var r=document.querySelector('b').getBoundingClientRect();return Math.round(r.top+2)})()"))))
      (is-equal #x0000FF (page-pixel browser x y)))))

#-(and clysm (not clysm-native))
(deftest element-from-point-retargets-shadow-trees
  ;; document.elementFromPoint and elementsFromPoint show a shadow tree
  ;; (open or closed) as its host and go on to the host's ancestors;
  ;; shadowRoot.elementFromPoint finds the element inside (as Chrome)
  (let ((browser (open-test-browser
                  "<body style='margin:0'><div id=o><template shadowrootmode=open><span style='display:block;height:20px'>x</span></template></div><div id=c><template shadowrootmode=closed><input style='display:block;margin:0;width:20px;height:20px'></template></div>")))
    (is-equal "DIV:o:DIV,BODY,HTML DIV:c:DIV,BODY,HTML"
              (browser-js browser "[10,30].map(y=>{const e=document.elementFromPoint(10,y);return e.tagName+':'+e.id+':'+document.elementsFromPoint(10,y).map(e=>e.tagName).join()}).join(' ')"))
    (is-equal "SPAN SPAN,DIV,BODY,HTML DIV"
              (browser-js browser "const r=o.shadowRoot;[r.elementFromPoint(10,10).tagName, r.elementsFromPoint(10,10).map(e=>e.tagName).join(), r.elementFromPoint(10,30).tagName].join(' ')"))))

#-(and clysm (not clysm-native))
(deftest opacity-paints-the-layer-as-one-picture
  ;; opacity applies to what the box and its descendants paint together:
  ;; the boxes that overlap in it do not show through each other (white
  ;; text on a black box with opacity 0.5 over black is gray 128, not
  ;; darker; the red box under the green one does not show). As Chrome.
  (let ((browser (open-test-browser
                  "<body style='margin:0;background:#000'>
<div style='opacity:.4;width:200px;height:100px;background:#00f;position:relative'>
<div style='position:absolute;left:20px;top:20px;width:60px;height:60px;background:#f00'></div>
<div style='position:absolute;left:50px;top:40px;width:60px;height:40px;background:#0f0'></div></div>
<div style='opacity:.5;width:200px;height:60px;position:relative'><div style='position:absolute;width:100px;height:60px;background:#fff;opacity:.5'></div><div style='position:absolute;left:50px;width:100px;height:60px;background:#fff'></div></div>")))
    (is-equal #x000066 (page-pixel browser 10 10))
    (is-equal #x660000 (page-pixel browser 30 30))
    (is-equal #x006600 (page-pixel browser 60 50))
    (is-equal #x404040 (page-pixel browser 25 130))
    (is-equal #x808080 (page-pixel browser 75 130))
    (is-equal #x808080 (page-pixel browser 125 130))))
