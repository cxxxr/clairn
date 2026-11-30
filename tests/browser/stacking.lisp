;;;; Tests of the painting order (stacking contexts) and of transforms: what
;;;; the window shows, and what elementFromPoint finds, which must agree.
;;;; SBCL only (layout needs fonts; the pixels come from the SBCL canvas).

(in-package :clairn.browser.tests)

#-clysm
(defun page-pixel (browser x y)
  "The color #xRRGGBB that the window shows at X, Y of the page's viewport."
  (let ((canvas (clairn.platform:make-canvas (clairn.browser:browser-width browser)
                                             (clairn.browser:browser-height browser))))
    (clairn.browser::browser-draw browser canvas)
    (logand #xFFFFFF
            (aref (clairn.platform:canvas-pixels canvas)
                  (+ (* (+ y clairn.browser::+toolbar-height+)
                        (clairn.platform:canvas-width canvas))
                     x)))))

#-clysm
(defun element-at (browser x y)
  (browser-js browser (format nil "(document.elementFromPoint(~D, ~D) || {}).id" x y)))

#-clysm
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

#-clysm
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

#-clysm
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

#-clysm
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

#-clysm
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

#-clysm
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

#-clysm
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

#-clysm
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

#-clysm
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
