;;;; Fonts, drawing and images on clysm: Canvas 2D of the host (the page of
;;;; the Electron shell).  Text is measured and rasterized by the host;
;;;; what is drawn where is decided by Clairn.

; mallet:suppress unused-imported-symbols -- os-window-p: the predicate of (defstruct os-window)
(defpackage :clairn/platform/clysm-canvas
  (:use :cl :clairn/util)
  (:import-from :clairn/platform/common #:*wake-window* #:canvas #:canvas-clear #:canvas-coverage
                                        #:canvas-draw-image #:canvas-draw-text
                                        #:canvas-draw-transformed #:canvas-fill-gradient
                                        #:canvas-fill-gradient-tiles #:canvas-fill-mask
                                        #:canvas-fill-polygon #:canvas-fill-rect
                                        #:canvas-fill-rounded-rect #:canvas-height
                                        #:canvas-keeps-pixels-p #:canvas-pixels #:canvas-pop-clip
                                        #:canvas-pop-layer #:canvas-push-clip #:canvas-push-layer
                                        #:canvas-save-png #:canvas-stroke-text #:canvas-width
                                        #:char-width #:clear-text-composition #:clipboard-text
                                        #:close-window #:current-window #:decode-image
                                        #:decode-image-now #:decode-svg #:default-font-family
                                        #:focused-os-window #:font #:font-ascent #:font-data
                                        #:font-descent #:font-size #:glyphs-differ-p #:image
                                        #:image-data
                                        #:image-decoder-available-p #:image-rgba-octets
                                        #:lazy-decoded-image #:main-window #:make-canvas #:make-font
                                        #:make-image #:make-image-from-rgba #:open-font
                                        #:open-window #:os-window #:os-window-p #:post-window-event
                                        #:raise-window #:register-web-font #:run-shell-command
                                        #:open-audio-output #:audio-output-write
                                        #:audio-output-queued #:set-audio-output-gain
                                        #:close-audio-output
                                        #:run-window #:schedule-tick #:events-pending-p #:set-application-metadata
                                        #:set-clipboard-text #:set-pointer-shape #:set-text-input-area
                                        #:set-window-class #:set-window-fullscreen #:set-window-icon
                                        #:set-window-minimum-size #:set-window-position
                                        #:set-window-size #:set-window-title #:show-file-dialog
                                        #:show-message-box #:svg-clip-supported-p
                                        #:svg-filter-supported-p #:svg-image-supported-p
                                        #:svg-marker-supported-p #:svg-text-supported-p
                                        #:svg-use-supported-p #:text-area-width #:text-control-width
                                        #:text-extent #:text-width #:window-fullscreen-p
                                        #:window-open-p #:window-position)
  (:import-from :clairn/platform/clysm #:host #:node-module))

(in-package :clairn/platform/clysm-canvas)

(defvar *gfx* nil "The JavaScript object with the drawing helpers.")

(defun gfx ()
  (or *gfx*
      (setf *gfx*
            (js:eval "({
  mc: null, current: '',
  measuring() {
    if (!this.mc) {
      if (typeof OffscreenCanvas === 'undefined')
        throw new Error('no canvas: run this command in the Electron shell (scripts/clairn-clysm)');
      this.mc = new OffscreenCanvas(8, 8).getContext('2d');
    }
    return this.mc;
  },
  metrics(font) {
    const mc = this.measuring();
    mc.font = font; this.current = font;
    const m = mc.measureText('x');
    // the line gap of the font is not in TextMetrics: the height of a line
    // of this font with line-height: normal tells it (its strut: no text,
    // which another font might set when this one has no glyph for it)
    let gap = 0;
    if (typeof document !== 'undefined' && document.body) {
      if (!this.probe) {
        this.probe = document.createElement('span');
        this.probe.style.cssText = 'position:absolute;visibility:hidden;white-space:nowrap;line-height:normal;left:-9999px;top:0';
        const inner = document.createElement('span');
        inner.style.cssText = 'display:inline-block;width:0;height:0';
        this.probe.appendChild(inner);
        document.body.appendChild(this.probe);
      }
      this.probe.style.font = font;
      this.probe.style.lineHeight = 'normal';
      const block = this.probe.getBoundingClientRect().height;
      gap = Math.max(0, Math.round(block) - Math.round(m.fontBoundingBoxAscent) - Math.round(m.fontBoundingBoxDescent));
    }
    return [m.fontBoundingBoxAscent, m.fontBoundingBoxDescent, m.actualBoundingBoxAscent,
            mc.measureText(' ').width, gap, mc.measureText('H').actualBoundingBoxAscent];
  },
  controlWidth(font, size) {
    // the content width of a one-line text field: the host's own
    if (typeof document === 'undefined' || !document.body) return -1;
    if (!this.inputProbe) {
      const input = document.createElement('input');
      input.style.cssText = 'position:absolute;visibility:hidden;left:-9999px;top:0;padding:0;border:0;box-sizing:content-box';
      document.body.appendChild(input);
      this.inputProbe = input;
    }
    this.inputProbe.style.font = font;
    this.inputProbe.size = size;
    return this.inputProbe.getBoundingClientRect().width;
  },
  areaWidth(font, cols) {
    // the width of a textarea of COLS columns without padding and border
    // (with the room of its scroll bar): the host's own
    if (typeof document === 'undefined' || !document.body) return -1;
    if (!this.areaProbe) {
      const area = document.createElement('textarea');
      area.style.cssText = 'position:absolute;visibility:hidden;left:-9999px;top:0;padding:0;border:0;box-sizing:content-box';
      document.body.appendChild(area);
      this.areaProbe = area;
    }
    this.areaProbe.style.font = font;
    this.areaProbe.cols = cols;
    return this.areaProbe.getBoundingClientRect().width;
  },
  extent(font, text) {
    // ascent and descent of a line of TEXT: larger than the font's own
    // when fallback fonts draw it.  The page's own text layout gives them:
    // the line box (line-height: normal) of TEXT, against that of an x
    // (the box of a span has the height of the first font only).
    if (typeof document === 'undefined' || !document.body) return null;
    const probe = (content) => {
      const outer = document.createElement('div');
      outer.style.cssText = 'position:absolute;visibility:hidden;white-space:nowrap;left:-9999px;top:0;line-height:normal';
      const span = document.createElement('span');
      span.textContent = content;
      const mark = document.createElement('span');
      mark.style.cssText = 'display:inline-block;width:0;height:0';
      outer.append(span, mark);
      document.body.appendChild(outer);
      return { outer, span, mark };
    };
    if (!this.extentProbe) this.extentProbe = [probe('x'), probe('')];
    const measure = (p) => {
      p.outer.style.font = font; p.outer.style.lineHeight = 'normal';
      const r = p.outer.getBoundingClientRect(), base = p.mark.getBoundingClientRect().bottom;
      return [base - r.top, r.bottom - base];
    };
    const [x, t] = this.extentProbe;
    t.span.textContent = text;
    const own = measure(x), line = measure(t);
    // -1: as the font's own
    return [line[0] > own[0] + 0.01 ? Math.round(line[0]) : -1,
            line[1] > own[1] + 0.01 ? Math.round(line[1]) : -1];
  },
  // Text in a family of featureFace: the canvas sets two fullwidth
  // punctuation marks together half-width once more after palt has made
  // them narrow (Chrome does not in a page); a word joiner keeps them apart.
  featureText(font, text) {
    return font.includes('clairn features ')
      ? text.replace(/([、。，．「」『』（）〔〕［］｛｝〈〉《》【】〘〙〖〗〝〟：；・　“‘”’])(?=[、。，．「」『』（）〔〕［］｛｝〈〉《》【】〘〙〖〗〝〟：；・　“‘”’])/g, '$1\\u2060')
      : text;
  },
  // The canvas does not kern CJK text (kana pairs of Noto Sans CJK), which
  // a page does: two or more such characters are measured in the page.
  pageKerns(font, text) {
    return text.length > 1 && typeof document !== 'undefined' && document.body
      && !font.includes('clairn features ') && /[\\u2e80-\\uffff]/.test(text);
  },
  kernSpan(font, text) {
    if (!this.kernProbe) {
      const span = document.createElement('span');
      span.style.cssText = 'position:absolute;visibility:hidden;white-space:pre;left:-9999px;top:0;'
        + 'text-autospace:no-autospace;text-spacing-trim:space-all';
      document.body.appendChild(span);
      this.kernProbe = span;
    }
    const span = this.kernProbe;
    if (span.clairnFont !== font) { span.style.font = font; span.clairnFont = font; }
    span.textContent = text;
    return span;
  },
  measure(font, text) {
    if (this.pageKerns(font, text)) {
      const span = this.kernSpan(font, text);
      // (the page's width is in 1/64 px: the canvas's unless they differ more)
      const page = span.getBoundingClientRect().width, own = this.canvasMeasure(font, text);
      return Math.abs(page - own) < 0.05 ? own : page;
    }
    return this.canvasMeasure(font, text);
  },
  // The pieces of TEXT to draw where the page puts them (with the kerning
  // the canvas does not do, as measure): [[start, end, x], ...], or null
  // when the canvas draws it all where the page does.  A piece breaks only
  // between two CJK characters.
  kernPieces(font, text) {
    if (!this.pageKerns(font, text) || /[\\u0590-\\u08ff\\ufb1d-\\ufdff\\ufe70-\\ufeff]/.test(text))
      return null;
    const key = font + '\\n' + text;
    if (!this.kernCache || this.kernCache.size > 4000) this.kernCache = new Map();
    if (this.kernCache.has(key)) return this.kernCache.get(key);
    const span = this.kernSpan(font, text), node = span.firstChild, range = document.createRange();
    const left = span.getBoundingClientRect().left;
    const cjk = (c) => (c >= 0x2e80 && c < 0xd800) || (c >= 0xf900 && c < 0xfb00) || (c >= 0xff00 && c < 0xfff0);
    const pieces = [];
    let start = 0, x = 0;
    for (let i = 1; i < text.length; i++) {
      if (!cjk(text.charCodeAt(i - 1)) || !cjk(text.charCodeAt(i))) continue;
      range.setStart(node, i); range.setEnd(node, i + 1);
      const at = range.getBoundingClientRect().left - left;
      if (Math.abs(at - x - this.canvasMeasure(font, text.slice(start, i))) > 0.05) {
        pieces.push([start, i, x]); start = i; x = at;
      }
    }
    const result = pieces.length ? (pieces.push([start, text.length, x]), pieces) : null;
    this.kernCache.set(key, result);
    return result;
  },
  canvasMeasure(font, text) {
    const mc = this.measuring();
    if (font !== this.current) { mc.font = font; this.current = font; }
    return mc.measureText(this.featureText(font, text)).width;
  },
  // Whether the fonts A and B (the same with other OpenType features) draw
  // TEXT with different glyphs: the canvas tells no glyphs, so their ink
  // boxes are compared.
  glyphsDiffer(a, b, text) {
    const mc = this.measuring();
    const box = (font) => {
      mc.font = font; this.current = font;
      const m = mc.measureText(text);
      return [m.width, m.actualBoundingBoxLeft, m.actualBoundingBoxRight,
              m.actualBoundingBoxAscent, m.actualBoundingBoxDescent];
    };
    const p = box(a), q = box(b);
    return p.some((v, i) => Math.abs(v - q[i]) > 0.01);
  },
  makeCanvas(w, h) {
    const ctx = new OffscreenCanvas(w, h).getContext('2d');
    ctx.fillStyle = '#fff'; ctx.fillRect(0, 0, w, h);
    ctx.textBaseline = 'alphabetic';
    ctx.clairnFont = ''; ctx.clairnFill = '';
    return ctx;
  },
  screenCanvas(canvas, w, h, scale) {
    canvas.width = Math.round(w * scale); canvas.height = Math.round(h * scale);
    canvas.style.width = w + 'px'; canvas.style.height = h + 'px';
    const ctx = canvas.getContext('2d', { alpha: false });
    ctx.setTransform(scale, 0, 0, scale, 0, 0);
    ctx.textBaseline = 'alphabetic';
    ctx.clairnFont = ''; ctx.clairnFill = '';
    return ctx;
  },
  fill(ctx, r, g, b, a) {
    const style = a >= 1 ? `rgb(${r},${g},${b})` : `rgba(${r},${g},${b},${a})`;
    if (style !== ctx.clairnFill) { ctx.fillStyle = style; ctx.clairnFill = style; }
  },
  clear(ctx, w, h, r, g, b) {
    ctx.clairnFill = '';
    ctx.fillStyle = `rgb(${r},${g},${b})`; ctx.fillRect(0, 0, w, h);
  },
  fillRect(ctx, x, y, w, h, r, g, b, a) {
    this.fill(ctx, r, g, b, a);
    const x0 = Math.round(x), y0 = Math.round(y);
    let x1 = Math.round(x + w), y1 = Math.round(y + h);
    if (x1 <= x0 && w > 0.3) x1 = x0 + 1;
    if (y1 <= y0 && h > 0.3) y1 = y0 + 1;
    if (x1 > x0 && y1 > y0) ctx.fillRect(x0, y0, x1 - x0, y1 - y0);
  },
  drawText(ctx, font, text, x, y, r, g, b, a) {
    if (font !== ctx.clairnFont) { ctx.font = font; ctx.clairnFont = font; }
    this.fill(ctx, r, g, b, a);
    const pieces = this.kernPieces(font, text);
    if (!pieces) ctx.fillText(this.featureText(font, text), x, Math.round(y));
    else for (const [s, e, dx] of pieces) ctx.fillText(text.slice(s, e), x + dx, Math.round(y));
  },
  strokeText(ctx, font, text, x, y, width, join, miter) {
    if (font !== ctx.clairnFont) { ctx.font = font; ctx.clairnFont = font; }
    ctx.save();
    ctx.strokeStyle = 'rgb(0,0,0)'; ctx.lineWidth = width;
    ctx.lineJoin = join; ctx.miterLimit = miter;
    const pieces = this.kernPieces(font, text);
    if (!pieces) ctx.strokeText(this.featureText(font, text), x, Math.round(y));
    else for (const [s, e, dx] of pieces) ctx.strokeText(text.slice(s, e), x + dx, Math.round(y));
    ctx.restore();
  },
  drawImage(ctx, image, x, y, w, h) {
    const x0 = Math.round(x), y0 = Math.round(y);
    ctx.drawImage(image, x0, y0, Math.max(1, Math.round(x + w) - x0), Math.max(1, Math.round(y + h) - y0));
  },
  clip(ctx, x, y, w, h) {
    ctx.save(); ctx.beginPath();
    const x0 = Math.round(x), y0 = Math.round(y);
    ctx.rect(x0, y0, Math.round(x + w) - x0, Math.round(y + h) - y0); ctx.clip();
  },
  unclip(ctx) {
    ctx.restore(); ctx.clairnFont = ''; ctx.clairnFill = '';
  },
  popLayer(ctx) {
    this.unclip(ctx);
    const e = ctx.clairnLayers && ctx.clairnLayers.pop();
    if (!e) return;
    const cw = e.x1 - e.x0, ch = e.y1 - e.y0, n = cw * ch;
    if (e.backdrop) {
      // opacity: what the layer drew over the region, put back on the
      // pixels from before it with the opacity (the layer as one picture,
      // so that what overlaps in it does not show through)
      const drawn = new OffscreenCanvas(cw, ch);
      drawn.getContext('2d').drawImage(ctx.canvas, e.x0, e.y0, cw, ch, 0, 0, cw, ch);
      ctx.save();
      ctx.setTransform(1, 0, 0, 1, 0, 0);
      ctx.globalAlpha = 1; ctx.globalCompositeOperation = 'source-over';
      ctx.clearRect(e.x0, e.y0, cw, ch);
      ctx.drawImage(e.backdrop, e.x0, e.y0);
      ctx.globalAlpha = e.opacity;
      ctx.drawImage(drawn, e.x0, e.y0);
      ctx.restore();
      return;
    }
    if (!e.saved) return;
    // the alpha of each group of layers (bottom layer first), added
    const total = new Float32Array(n);
    for (const group of e.groups) {
      let alpha = null;
      for (const layer of group) {
        const mc = new OffscreenCanvas(cw, ch).getContext('2d');
        mc.setTransform(e.m.a, e.m.b, e.m.c, e.m.d, e.m.e - e.x0, e.m.f - e.y0);
        if (layer.clip.length) {
          const [lx, ly, lw, lh] = layer.clip;
          mc.beginPath(); mc.rect(lx, ly, lw, lh); mc.clip();
        }
        if (layer.kind) this.drawMask(mc, { x: e.x, y: e.y, w: e.w, h: e.h, kind: layer.kind,
                                             geom: layer.geom, stops: layer.stops, image: layer.image });
        const px = mc.getImageData(0, 0, cw, ch).data, s = new Float32Array(n);
        for (let i = 0, j = 0; j < n; i += 4, j++)
          s[j] = layer.mode === 'luminance'
            ? px[i + 3] / 255 * (0.2125 * px[i] + 0.7154 * px[i + 1] + 0.0721 * px[i + 2]) / 255
            : px[i + 3] / 255;
        if (!alpha) { alpha = s; continue; }
        const op = layer.composite;
        for (let j = 0; j < n; j++) {
          const a = s[j], b = alpha[j];
          alpha[j] = op === 'subtract' ? a * (1 - b) : op === 'intersect' ? a * b
            : op === 'exclude' ? a * (1 - b) + b * (1 - a) : a + b * (1 - a);
        }
      }
      if (alpha) for (let j = 0; j < n; j++) total[j] += alpha[j];
    }
    const now = ctx.getImageData(e.x0, e.y0, cw, ch), d = now.data, o = e.saved.data;
    for (let i = 0; i < d.length; i += 4) {
      const a = Math.min(1, total[i >> 2]) * e.opacity;
      if (a >= 1) continue;
      for (let k = 0; k < 4; k++) d[i + k] = o[i + k] + (d[i + k] - o[i + k]) * a;
    }
    ctx.putImageData(now, e.x0, e.y0);
  },
  drawMask(mc, e) {
    // the tiles of the mask image that are over the layer's rectangle
    const [tx, ty, tw, th, rx, ry] = e.geom;
    if (!(tw > 1e-6 && th > 1e-6)) return;
    // RX, RY: the distance from a tile to the next (0: not repeated)
    const px = rx > 1e-6 ? rx : 0, py = ry > 1e-6 ? ry : 0;
    const x0 = px ? tx - px * Math.ceil((tx - e.x) / px) : tx;
    const y0 = py ? ty - py * Math.ceil((ty - e.y) / py) : ty;
    const x1 = px ? e.x + e.w : tx + tw, y1 = py ? e.y + e.h : ty + th;
    // tiles side by side meet at a pixel's edge (no seam between them)
    const m = mc.getTransform(), straight = m.b === 0 && m.c === 0 && m.a > 0 && m.d > 0;
    const snapX = (v) => straight ? (Math.round(v * m.a + m.e) - m.e) / m.a : v;
    const snapY = (v) => straight ? (Math.round(v * m.d + m.f) - m.f) / m.d : v;
    let count = 0;
    for (let ay = y0; ay < y1 && count < 4000; ay += py || th)
      for (let ax = x0; ax < x1 && count < 4000; ax += px || tw, count++) {
        const cx0 = snapX(ax), cy0 = snapY(ay);
        mc.save(); mc.beginPath(); mc.rect(cx0, cy0, snapX(ax + tw) - cx0, snapY(ay + th) - cy0); mc.clip();
        if (e.kind === 'image') {
          if (e.image) mc.drawImage(e.image, ax, ay, tw, th);
        } else {
          this.gradientTile(mc, e.kind, ax, ay, tw, th, e.geom, e.stops);
        }
        mc.restore();
      }
  },
  addStops(g, stops, lo, hi, repeating) {
    // STOPS (position r g b a, flat) from LO to HI of the gradient line,
    // repeated when REPEATING, as the color stops 0..1 of G
    const n = stops.length;
    if (!n) return;
    const list = [];
    const first = stops[0], period = stops[n - 5] - first;
    if (repeating && period > 1e-9 && (hi - lo) / period < 4000) {
      const k0 = Math.floor((lo - first) / period), k1 = Math.ceil((hi - first) / period);
      for (let k = k0; k <= k1; k++)
        for (let i = 0; i < n; i += 5)
          list.push([stops[i] + k * period, stops[i + 1], stops[i + 2], stops[i + 3], stops[i + 4]]);
    } else {
      for (let i = 0; i < n; i += 5) list.push(stops.slice(i, i + 5));
    }
    // the color at T; BELOW: as it comes to T from below (at a hard stop)
    const at = (t, below) => {
      let lower = list[0], upper = list[0];
      for (const s of list) {
        if (below ? s[0] < t : s[0] <= t) { lower = upper = s; } else { upper = s; break; }
      }
      const span = upper[0] - lower[0], f = span > 0 ? (t - lower[0]) / span : 0;
      return [t, ...[1, 2, 3, 4].map((j) => lower[j] + f * (upper[j] - lower[j]))];
    };
    const span = hi - lo > 1e-9 ? hi - lo : 1e-9;
    const css = (s) => 'rgba(' + Math.round(s[1]) + ',' + Math.round(s[2]) + ',' + Math.round(s[3]) + ',' + s[4] + ')';
    g.addColorStop(0, css(at(lo)));
    for (const s of list) if (s[0] > lo && s[0] < hi) g.addColorStop((s[0] - lo) / span, css(s));
    g.addColorStop(1, css(at(hi, true)));
  },
  gradientTile(mc, kind, ax, ay, tw, th, geom, stops) {
    // one tile of a gradient at AX, AY (clipped by the caller)
    const repeating = geom[geom.length - 1] > 0, n = stops.length;
    if (kind === 'linear') {
      const rad = geom[6] * Math.PI / 180, dx = Math.sin(rad), dy = -Math.cos(rad);
      const len = Math.abs(tw * dx) + Math.abs(th * dy), cx = ax + tw / 2, cy = ay + th / 2;
      const g = mc.createLinearGradient(cx - dx * len / 2, cy - dy * len / 2, cx + dx * len / 2, cy + dy * len / 2);
      this.addStops(g, stops, 0, 1, repeating);
      mc.fillStyle = g;
      mc.fillRect(ax - tw, ay - th, 3 * tw, 3 * th);  // (the caller clips it)
    } else if (kind === 'radial') {
      const [cx, cy, rw, rh] = geom.slice(6);
      if (rw > 0 && rh > 0) {
        // the farthest corner of the tile, in radii
        let far = 1;
        for (const [px, py] of [[0, 0], [tw, 0], [0, th], [tw, th]])
          far = Math.max(far, Math.hypot((px - cx) / rw, (py - cy) / rh));
        mc.save();
        mc.translate(ax + cx, ay + cy); mc.scale(1, rh / rw);
        const g = mc.createRadialGradient(0, 0, 0, 0, 0, rw * far);
        this.addStops(g, stops, 0, far, repeating);
        mc.fillStyle = g;
        mc.fillRect(-1e5, -1e5, 2e5, 2e5);
        mc.restore();
      } else if (n) {
        mc.fillStyle = 'rgba(' + stops[n - 4] + ',' + stops[n - 3] + ',' + stops[n - 2] + ',' + stops[n - 1] + ')';
        mc.fillRect(ax - tw, ay - th, 3 * tw, 3 * th);  // (the caller clips it)
      }
    } else if (kind === 'conic') {
      const [cx, cy, angle] = geom.slice(6);
      const g = mc.createConicGradient((angle - 90) * Math.PI / 180, ax + cx, ay + cy);
      this.addStops(g, stops, 0, 1, repeating);
      mc.fillStyle = g;
      mc.fillRect(ax - tw, ay - th, 3 * tw, 3 * th);  // (the caller clips it)
    }
  },
  gradientTiles(ctx, x, y, w, h, kind, geom, stops) {
    ctx.save(); ctx.beginPath();
    const x0 = Math.round(x), y0 = Math.round(y);
    ctx.rect(x0, y0, Math.round(x + w) - x0, Math.round(y + h) - y0); ctx.clip();
    this.drawMask(ctx, { x, y, w, h, kind, geom, stops });
    ctx.restore();
    ctx.clairnFill = '';
  },
  gradient(ctx, x, y, w, h, angle, stops, exact) {
    const rad = angle * Math.PI / 180, dx = Math.sin(rad), dy = -Math.cos(rad);
    const len = Math.abs(w * dx) + Math.abs(h * dy), cx = x + w / 2, cy = y + h / 2;
    const g = ctx.createLinearGradient(cx - dx * len / 2, cy - dy * len / 2, cx + dx * len / 2, cy + dy * len / 2);
    this.addStops(g, stops, 0, 1, false);
    ctx.fillStyle = g; ctx.clairnFill = '';
    if (exact) ctx.fillRect(x, y, w, h);
    else ctx.fillRect(Math.round(x), Math.round(y), Math.round(x + w) - Math.round(x), Math.round(y + h) - Math.round(y));
  },
  rrectPath(ctx, x, y, w, h, radii) {
    const m = Math.min(w, h) / 2;
    ctx.roundRect(x, y, w, h, radii.map((r) => Math.max(0, Math.min(r, m))));
  },
  fillPolygon(ctx, points, r, g, b, a) {
    ctx.beginPath();
    ctx.moveTo(points[0], points[1]);
    for (let i = 2; i + 1 < points.length; i += 2) ctx.lineTo(points[i], points[i + 1]);
    ctx.closePath();
    this.fill(ctx, r, g, b, a);
    ctx.fill('nonzero');
  },
  fillRRect(ctx, x, y, w, h, radii, r, g, b, a, blur, inner) {
    ctx.save();
    ctx.beginPath();
    if (blur > 0) {
      // only the soft edge is wanted: the shape is drawn far away and its
      // shadow falls where the shape should be
      const far = 100000;
      if (inner) {
        // leave out the box that casts the shadow
        ctx.rect(x - 2 * blur - 4, y - 2 * blur - 4, w + 4 * blur + 8, h + 4 * blur + 8);
        this.rrectPath(ctx, inner[0], inner[1], inner[2], inner[3], inner[4]);
        ctx.clip('evenodd');
        ctx.beginPath();
      }
      ctx.shadowColor = `rgba(${r},${g},${b},${a})`;
      ctx.shadowBlur = blur * 1.0;
      // (the offset is in the canvas's pixels: the far point through the transform)
      const t = ctx.getTransform();
      ctx.shadowOffsetX = far * t.a; ctx.shadowOffsetY = far * t.b;
      this.rrectPath(ctx, x - far, y, w, h, radii);
      ctx.fillStyle = '#000';
      ctx.fill();
    } else {
      this.rrectPath(ctx, x, y, w, h, radii);
      if (inner) this.rrectPath(ctx, inner[0], inner[1], inner[2], inner[3], inner[4]);
      ctx.fillStyle = `rgba(${r},${g},${b},${a})`;
      ctx.fill(inner ? 'evenodd' : 'nonzero');
    }
    ctx.restore();
    ctx.clairnFill = '';
  },
  addMaskLayer(ctx, group, composite, mode, clip, kind, geom, stops, image) {
    // a layer of the mask of the next pushLayer, on those of GROUP given before
    const groups = ctx.clairnMask || (ctx.clairnMask = []);
    while (groups.length <= group) groups.push([]);
    groups[group].push({ composite, mode, clip, kind, geom, stops, image });
  },
  pushLayer(ctx, x, y, w, h, radii, opacity, masked) {
    // a mask or an opacity: the pixels of the region are kept, to be mixed
    // with what is drawn (by the mask's alpha and the opacity) when the
    // layer ends.  (A globalAlpha would draw each item of the layer
    // translucent on the one under it.)
    let entry = null;
    const groups = ctx.clairnMask || [];
    ctx.clairnMask = null;
    if (masked || opacity < 1) {
      const m = ctx.getTransform();
      const xs = [], ys = [];
      for (const [px, py] of [[x, y], [x + w, y], [x, y + h], [x + w, y + h]]) {
        xs.push(m.a * px + m.c * py + m.e); ys.push(m.b * px + m.d * py + m.f);
      }
      const x0 = Math.max(0, Math.floor(Math.min(...xs))), y0 = Math.max(0, Math.floor(Math.min(...ys)));
      const x1 = Math.min(ctx.canvas.width, Math.ceil(Math.max(...xs)));
      const y1 = Math.min(ctx.canvas.height, Math.ceil(Math.max(...ys)));
      const some = x1 > x0 && y1 > y0;
      entry = { x0, y0, x1, y1, m, x, y, w, h, groups, opacity: Math.max(0, opacity),
                saved: masked && some ? ctx.getImageData(x0, y0, x1 - x0, y1 - y0) : null,
                backdrop: null };
      if (!masked && some) {
        entry.backdrop = new OffscreenCanvas(x1 - x0, y1 - y0);
        entry.backdrop.getContext('2d').drawImage(ctx.canvas, x0, y0, x1 - x0, y1 - y0,
                                                  0, 0, x1 - x0, y1 - y0);
      }
    }
    (ctx.clairnLayers || (ctx.clairnLayers = [])).push(entry);
    ctx.save();
    ctx.beginPath();
    if (radii) this.rrectPath(ctx, x, y, w, h, radii); else ctx.rect(x, y, w, h);
    ctx.clip();
  },
  transform(ctx, a, b, c, d, e, f) {
    ctx.save(); ctx.transform(a, b, c, d, e, f);
  },
  clearAll(ctx) {
    ctx.save(); ctx.setTransform(1, 0, 0, 1, 0, 0);
    ctx.clearRect(0, 0, ctx.canvas.width, ctx.canvas.height); ctx.restore();
  },
  drawProjected(ctx, group, x0, y0, lw, lh, zoom, h) {
    // the canvas GROUP (the rectangle x0 y0 lw lh at ZOOM) through the 3x3
    // matrix H: in N x N cells, two triangles each, through the affine
    // matrix of its corners (a little wider, so that no seam shows; each
    // replaces what is under it on a canvas of its own, so that where they
    // overlap a translucent picture is not drawn twice)
    const hm = Array.from(h, Number);
    const m = ctx.getTransform();
    const at = (u, v) => {
      const q = hm[6] * u + hm[7] * v + hm[8];
      return q > 1e-6 ? [(hm[0] * u + hm[1] * v + hm[2]) / q, (hm[3] * u + hm[4] * v + hm[5]) / q] : null;
    };
    const n = 16, image = group.canvas;
    // the pixels of CTX the picture can cover
    const xs = [], ys = [];
    for (const [u, v] of [[x0, y0], [x0 + lw, y0], [x0, y0 + lh], [x0 + lw, y0 + lh]]) {
      const p = at(u, v);
      if (!p) { xs.length = 0; break; }
      xs.push(m.a * p[0] + m.c * p[1] + m.e); ys.push(m.b * p[0] + m.d * p[1] + m.f);
    }
    const bx0 = xs.length ? Math.max(0, Math.floor(Math.min(...xs)) - 2) : 0;
    const by0 = xs.length ? Math.max(0, Math.floor(Math.min(...ys)) - 2) : 0;
    const bx1 = xs.length ? Math.min(ctx.canvas.width, Math.ceil(Math.max(...xs)) + 2) : ctx.canvas.width;
    const by1 = xs.length ? Math.min(ctx.canvas.height, Math.ceil(Math.max(...ys)) + 2) : ctx.canvas.height;
    if (bx1 <= bx0 || by1 <= by0) return;
    const out = new OffscreenCanvas(bx1 - bx0, by1 - by0), oc = out.getContext('2d');
    oc.setTransform(m.a, m.b, m.c, m.d, m.e - bx0, m.f - by0);
    oc.globalCompositeOperation = 'copy';
    const tri = (s0, s1, s2) => {
      const d0 = at(s0[0], s0[1]), d1 = at(s1[0], s1[1]), d2 = at(s2[0], s2[1]);
      if (!d0 || !d1 || !d2) return;
      // source (texels) -> destination
      const sx0 = (s0[0] - x0) * zoom, sy0 = (s0[1] - y0) * zoom;
      const sx1 = (s1[0] - x0) * zoom, sy1 = (s1[1] - y0) * zoom;
      const sx2 = (s2[0] - x0) * zoom, sy2 = (s2[1] - y0) * zoom;
      const det = (sx1 - sx0) * (sy2 - sy0) - (sx2 - sx0) * (sy1 - sy0);
      if (Math.abs(det) < 1e-12) return;
      const ux = [d1[0] - d0[0], d2[0] - d0[0]], uy = [d1[1] - d0[1], d2[1] - d0[1]];
      const a = (ux[0] * (sy2 - sy0) - ux[1] * (sy1 - sy0)) / det;
      const c = (ux[1] * (sx1 - sx0) - ux[0] * (sx2 - sx0)) / det;
      const b = (uy[0] * (sy2 - sy0) - uy[1] * (sy1 - sy0)) / det;
      const d = (uy[1] * (sx1 - sx0) - uy[0] * (sx2 - sx0)) / det;
      const e = d0[0] - a * sx0 - c * sy0, f = d0[1] - b * sx0 - d * sy0;
      const cx = (d0[0] + d1[0] + d2[0]) / 3, cy = (d0[1] + d1[1] + d2[1]) / 3;
      const grow = (p) => {
        const dx = p[0] - cx, dy = p[1] - cy, l = Math.hypot(dx, dy) || 1;
        return [p[0] + 0.6 * dx / l, p[1] + 0.6 * dy / l];
      };
      const g0 = grow(d0), g1 = grow(d1), g2 = grow(d2);
      oc.save();
      oc.beginPath(); oc.moveTo(g0[0], g0[1]); oc.lineTo(g1[0], g1[1]); oc.lineTo(g2[0], g2[1]);
      oc.closePath(); oc.clip();
      oc.transform(a, b, c, d, e, f);
      oc.drawImage(image, 0, 0);
      oc.restore();
    };
    for (let j = 0; j < n; j++) {
      for (let i = 0; i < n; i++) {
        const u0 = x0 + lw * i / n, u1 = x0 + lw * (i + 1) / n;
        const v0 = y0 + lh * j / n, v1 = y0 + lh * (j + 1) / n;
        tri([u0, v0], [u1, v0], [u0, v1]);
        tri([u1, v0], [u1, v1], [u0, v1]);
      }
    }
    ctx.save(); ctx.setTransform(1, 0, 0, 1, 0, 0);
    ctx.drawImage(out, bx0, by0);
    ctx.restore();
    ctx.clairnFont = ''; ctx.clairnFill = '';
  },
  fillMask(ctx, image, x, y, w, h, r, g, b, a) {
    const t = ctx.getTransform(), scale = Math.hypot(t.a, t.b) || 1;
    const pw = Math.max(1, Math.round(w * scale)), ph = Math.max(1, Math.round(h * scale));
    const layer = new OffscreenCanvas(pw, ph);
    const lc = layer.getContext('2d');
    lc.drawImage(image, 0, 0, pw, ph);
    lc.globalCompositeOperation = 'source-in';
    lc.fillStyle = `rgba(${r},${g},${b},${a})`;
    lc.fillRect(0, 0, pw, ph);
    ctx.drawImage(layer, x, y, w, h);
  },
  rasterize(image, w, h) {
    // (createImageBitmap of an SVG image without a size of its own is empty)
    const canvas = new OffscreenCanvas(w, h);
    canvas.getContext('2d').drawImage(image, 0, 0, w, h);
    return canvas.transferToImageBitmap();
  },
  async decodeSvg(bytes, w, h) {
    try {
      const url = URL.createObjectURL(new Blob([bytes], { type: 'image/svg+xml' }));
      const image = new Image();
      await new Promise((resolve, reject) => { image.onload = resolve; image.onerror = reject; image.src = url; });
      URL.revokeObjectURL(url);
      return this.rasterize(image, Math.max(1, Math.round(w)), Math.max(1, Math.round(h)));
    } catch (e) { return null; }
  },
  async addFont(family, bytes, weight, style, unicodeRange, sizeAdjust, stretch) {
    try {
      sizeAdjust = (Number(sizeAdjust || 10000) / 100) + '%';
      const axes = this.fontAxes(bytes);
      if (weight === 'auto') {
        // (no font-weight: the weights of the wght axis of a variable font)
        const wght = axes.find((a) => a.tag === 'wght');
        weight = wght ? Math.max(1, wght.min) + ' ' + Math.min(1000, wght.max) : '400';
      }
      // STRETCH: the font-stretch of the @font-face, \"min max\" (none: '')
      const range = stretch ? stretch.split(' ').map(Number) : null;
      const descriptors = { weight, style, unicodeRange, sizeAdjust };
      if (range) descriptors.stretch = range[0] + '% ' + range[1] + '%';
      const face = new FontFace(family, bytes, descriptors);
      await face.load();
      document.fonts.add(face);
      // (kept for the faces with OpenType features or variations: featureFace)
      const key = family.toLowerCase();
      (this.webFaces[key] ||= []).push({ bytes, weight, style, unicodeRange, sizeAdjust, axes, range });
      return true;
    } catch (e) { return false; }
  },
  // The axes of the variable font in BYTES (TrueType, OpenType, WOFF,
  // WOFF2): a list of { tag, min, def, max }, empty when it is not one.
  fontAxes(bytes) {
    try {
      const u8 = bytes instanceof Uint8Array ? bytes : new Uint8Array(bytes);
      const view = new DataView(u8.buffer, u8.byteOffset, u8.byteLength);
      const tag = (at) => String.fromCharCode(u8[at], u8[at + 1], u8[at + 2], u8[at + 3]);
      const zlib = require('node:zlib');
      let fvar = null;
      const sig = tag(0);
      if (sig === 'wOFF') {
        const count = view.getUint16(12);
        for (let i = 0; i < count; i++) {
          const at = 44 + i * 20;
          if (tag(at) !== 'fvar') continue;
          const offset = view.getUint32(at + 4), length = view.getUint32(at + 8);
          const orig = view.getUint32(at + 12), data = u8.subarray(offset, offset + length);
          fvar = length < orig ? new Uint8Array(zlib.inflateSync(data)) : data;
        }
      } else if (sig === 'wOF2') {
        // (the tables in one Brotli stream, after the directory)
        const known = ['cmap','head','hhea','hmtx','maxp','name','OS/2','post','cvt ','fpgm','glyf','loca',
                       'prep','CFF ','VORG','EBDT','EBLC','gasp','hdmx','kern','LTSH','PCLT','VDMX','vhea',
                       'vmtx','BASE','GDEF','GPOS','GSUB','EBSC','JSTF','MATH','CBDT','CBLC','COLR','CPAL',
                       'SVG ','sbix','acnt','avar','bdat','bloc','bsln','cvar','fdsc','feat','fmtx','fvar',
                       'gvar','hsty','just','lcar','mort','morx','opbd','prop','trak','Zapf','Silf','Glat',
                       'Gloc','Feat','Sill'];
        if (tag(4) === 'ttcf') return [];
        const count = view.getUint16(12), compressed = view.getUint32(20);
        let at = 48, start = -1, length = 0, offset = 0;
        const base128 = () => {
          let v = 0;
          for (let k = 0; k < 5; k++) { const b = u8[at++]; v = v * 128 + (b & 127); if (!(b & 128)) break; }
          return v;
        };
        for (let i = 0; i < count; i++) {
          const flags = u8[at++];
          let name = known[flags & 63];
          if ((flags & 63) === 63) { name = tag(at); at += 4; }
          const version = flags >> 6;
          let size = base128();
          const transformed = (name === 'glyf' || name === 'loca') ? version === 0 : version !== 0;
          if (transformed) size = base128();
          if (name === 'fvar') { start = offset; length = size; }
          offset += size;
        }
        if (start < 0) return [];
        const all = new Uint8Array(zlib.brotliDecompressSync(u8.subarray(at, at + compressed)));
        fvar = all.subarray(start, start + length);
      } else {
        const count = view.getUint16(4);
        for (let i = 0; i < count; i++) {
          const at = 12 + i * 16;
          if (tag(at) === 'fvar')
            fvar = u8.subarray(view.getUint32(at + 8), view.getUint32(at + 8) + view.getUint32(at + 12));
        }
      }
      if (!fvar) return [];
      const fv = new DataView(fvar.buffer, fvar.byteOffset, fvar.byteLength);
      const axesAt = fv.getUint16(4), axisCount = fv.getUint16(8), axisSize = fv.getUint16(10);
      const axes = [];
      for (let i = 0; i < axisCount; i++) {
        const at = axesAt + i * axisSize;
        axes.push({ tag: String.fromCharCode(fvar[at], fvar[at + 1], fvar[at + 2], fvar[at + 3]),
                    min: fv.getInt32(at + 4) / 65536, def: fv.getInt32(at + 8) / 65536,
                    max: fv.getInt32(at + 12) / 65536 });
      }
      return axes;
    } catch (e) { return []; }
  },
  webFaces: {},
  // Make ALIAS a family that draws FAMILY (a web font, or the installed face
  // that fontconfig gives for it at WEIGHT and STYLE) with the OpenType
  // features SETTINGS (canvas text has no font-feature-settings).  GENERIC:
  // FAMILY is a fontconfig name that stands for another family.  STRETCH:
  // the font-stretch, a percentage (canvas text has none): of a web font,
  // the faces nearest to it, with wdth within their font-stretch.
  async featureFace(alias, family, weight, style, settings, generic, variations, stretch) {
    try {
      const faces = [];
      settings = settings || 'normal';
      // VARIATIONS: lines of a tag and its value, none for the default of
      // the axis (font-optical-sizing: none)
      const wanted = (variations || '').split('\\n').filter((l) => l.length >= 4)
                       .map((l) => [l.slice(0, 4), l.slice(4)]);
      stretch = Number(stretch || 100);
      // (RANGE: the font-stretch of the @font-face, null for none)
      const variationSettings = (axes, range) => {
        const parts = [];
        for (const [tag, value] of wanted) {
          const axis = axes.find((a) => a.tag === tag);
          if (value !== '') parts.push(\"'\" + tag + \"' \" + Number(value));
          else if (axis) parts.push(\"'\" + tag + \"' \" + axis.def);
        }
        if (!wanted.some(([tag]) => tag === 'wdth')) {
          if (range) parts.unshift(\"'wdth' \" + Math.max(range[0], Math.min(range[1], stretch)));
          else if (stretch !== 100) parts.unshift(\"'wdth' \" + stretch);
        }
        return parts.length ? parts.join(', ') : 'normal';
      };
      // (as font-stretch-score: 0 in the range; at or below 100% the
      // narrower faces first, above it the wider; none given: 100%)
      const stretchScore = ([min, max]) =>
        min <= stretch && stretch <= max ? 0
        : stretch <= 100 ? (max < stretch ? stretch - max : 10000 + min - stretch)
        : (min > stretch ? min - stretch : 10000 + stretch - max);
      let web = this.webFaces[family.toLowerCase()];
      if (web) {
        const best = Math.min(...web.map((f) => stretchScore(f.range || [100, 100])));
        web = web.filter((f) => stretchScore(f.range || [100, 100]) === best);
        for (const f of web)
          faces.push(new FontFace(alias, f.bytes, { weight: f.weight, style: f.style,
                                                    unicodeRange: f.unicodeRange,
                                                    sizeAdjust: f.sizeAdjust,
                                                    featureSettings: settings,
                                                    variationSettings: variationSettings(f.axes || [], f.range) }));
      } else {
        const fcWeight = weight <= 150 ? 0 : weight <= 250 ? 40 : weight <= 350 ? 50 : weight <= 450 ? 80
                       : weight <= 550 ? 100 : weight <= 650 ? 180 : weight <= 750 ? 200 : weight <= 850 ? 205 : 210;
        const name = family.replace(/[-:,]/g, (c) => '\\\\' + c);
        const out = require('node:child_process').execFileSync('fc-match',
          ['-f', '%{family}\\n%{fullname[0]}\\n%{postscriptname}',
           name + ':weight=' + fcWeight + ':slant=' + (style === 'italic' ? 100 : 0)],
          { encoding: 'utf8' }).split('\\n');
        // (fontconfig gives another family for one that is not installed)
        if (!generic && !out[0].split(',').some((f) => f.toLowerCase() === family.toLowerCase()))
          return false;
        const src = [out[1], out[2]].filter((n) => n).map((n) => 'local(\"' + n.replace(/\"/g, '') + '\")');
        if (!src.length) return false;
        faces.push(new FontFace(alias, src.join(', '), { weight: String(weight), style,
                                                         featureSettings: settings,
                                                         variationSettings: variationSettings([], null) }));
      }
      for (const face of faces) { await face.load(); document.fonts.add(face); }
      return true;
    } catch (e) { return false; }
  },
  async decode(bytes) {
    const head = new TextDecoder('latin1').decode(bytes.subarray(0, 512));
    const svg = /<svg[\\s>]/i.test(head) || /^\\s*<\\?xml/.test(head);
    try {
      if (svg) {
        const url = URL.createObjectURL(new Blob([bytes], { type: 'image/svg+xml' }));
        const image = new Image();
        await new Promise((resolve, reject) => { image.onload = resolve; image.onerror = reject; image.src = url; });
        const w = image.naturalWidth || 300, h = image.naturalHeight || 150;
        URL.revokeObjectURL(url);
        return this.rasterize(image, w, h);
      }
      return await createImageBitmap(new Blob([bytes]));
    } catch (e) { return null; }
  },
  coverage(ctx) {
    const c = ctx.canvas, d = ctx.getImageData(0, 0, c.width, c.height).data;
    const out = new Uint8Array(c.width * c.height);
    for (let i = 0; i < out.length; i++) out[i] = 255 - d[4 * i + 2];
    return out;
  },
  imageRgba(image) {
    const w = image.width, h = image.height;
    const c = new OffscreenCanvas(w, h), cx = c.getContext('2d');
    cx.drawImage(image, 0, 0);
    return new Uint8Array(cx.getImageData(0, 0, w, h).data.buffer);
  },
  rgbaImage(w, h, bytes) {
    const c = new OffscreenCanvas(w, h);
    c.getContext('2d').putImageData(new ImageData(new Uint8ClampedArray(bytes.buffer, bytes.byteOffset, w * h * 4), w, h), 0, 0);
    return c;
  },
  async savePng(ctx, path, height) {
    let canvas = ctx.canvas;
    if (height < canvas.height) {
      const cut = new OffscreenCanvas(canvas.width, height);
      cut.getContext('2d').drawImage(canvas, 0, 0);
      canvas = cut;
    }
    const blob = await canvas.convertToBlob({ type: 'image/png' });
    require('node:fs').writeFileSync(path, new Uint8Array(await blob.arrayBuffer()));
    return true;
  },
})"))))

;;; ---- fonts

(defstruct font-data
  css                        ; the CSS font shorthand, a JavaScript-ready string
  (chars (make-hash-table))  ; char code -> width
  (strings (make-hash-table :test 'equal)))

(defvar *fonts* (make-hash-table :test 'equal))

(defvar *feature-families* (make-hash-table :test 'equal)
  "(family weight italic settings) -> the family made for it by
featureFace, or :none.")

(defvar *feature-family-count* 0)

(defvar *default-font-family* nil)

(defun default-font-family ()
  "The name of the family used when a style names no installed font: what
fontconfig gives for a name it does not know, as on SBCL."
  (or *default-font-family*
      (setf *default-font-family*
            (or (handler-case
                 (let ((name (js:call (node-module "node:child_process") "execFileSync"
                                      "fc-match"
                                      (vector "-f" "%{family[0]}" "clairn nonexistent font")
                                      (js:object "encoding" "utf8"))))
                   (and (stringp name) (plusp (length name)) name)) (error () nil))
                "sans-serif"))))

(defvar *system-ui-family* nil)

(defun system-ui-family ()
  "The family that system-ui stands for (the shell asks fontconfig)."
  (or *system-ui-family*
      (setf *system-ui-family*
            (let* ((host (host))
                   (name (and host (js:get host "systemUi"))))
              (if (and (stringp name) (plusp (length name))) name "sans-serif")))))

(defun css-font-string (families size weight italic)
  (with-output-to-string (out)
    (when italic (write-string "italic " out))
    (format out "~D " (round weight))
    ;; the size with up to three decimals
    (multiple-value-bind (whole fraction) (floor (round (* size 1000)) 1000)
      (if (zerop fraction)
          (format out "~Dpx " whole)
          (format out "~D.~3,'0Dpx " whole fraction)))
    (let ((first t))
      ;; (generic families that Chrome on Linux does not know are left out,
      ;; as on SBCL: the next family is used)
      (dolist (family (or (remove-if (lambda (f)
                                       (member f '(:ui-sans-serif :ui-serif :ui-monospace
                                                   :ui-rounded :math :fangsong)))
                                     families)
                          '(:standard)))
        (if first (setf first nil) (write-string ", " out))
        (cond ((eq family :standard) (write-string "\"clairn standard font\"" out))
              ((eq family :system-ui)
               (format out "\"~A\"" (system-ui-family)))
              ((keywordp family) (write-string (string-downcase (symbol-name family)) out))
              (t (write-char #\" out)
                 (loop for c across family
                       do (unless (or (char= c #\") (char= c #\\)) (write-char c out)))
                 (write-char #\" out)))))))

(defun feature-settings-string (features)
  "The CSS font-feature-settings for FEATURES, a list of (tag . value)."
  (format nil "~{~A~^, ~}"
          (mapcar (lambda (f) (format nil "\"~A\" ~D" (car f) (cdr f))) features)))

(defun decimal-string (value)
  "The real VALUE with up to three decimals, for JavaScript."
  (if (integerp value)
      (format nil "~D" value)
      (let ((n (round (* value 1000))))
        (multiple-value-bind (whole fraction) (floor (abs n) 1000)
          (format nil "~:[~;-~]~D.~3,'0D" (minusp n) whole fraction)))))

(defun variations-string (variations)
  "VARIATIONS, a list of (tag . value), for featureFace: a line of each tag
and its value (none: the default of the axis)."
  (with-output-to-string (out)
    (dolist (v variations)
      (when (and (= (length (car v)) 4)
                 (notany (lambda (c) (member c '(#\Newline #\" #\' #\\))) (car v)))
        (write-string (car v) out)
        (when (cdr v)
          (write-string (decimal-string (cdr v)) out))
        (terpri out)))))

(defun feature-families (families weight italic features &optional variations (stretch 100))
  "FAMILIES with each family replaced by one that applies FEATURES,
VARIATIONS and STRETCH (font-stretch), where the host could make one."
  (let ((settings (concatenate 'string (feature-settings-string features) "|"
                               (variations-string variations)))
        (style (if italic "italic" "normal")))
    (mapcar
     (lambda (family)
       (let* ((name (cond ((stringp family) family)
                          ((member family '(:sans-serif :serif :monospace :cursive :fantasy))
                           (string-downcase (symbol-name family)))
                          ((eq family :system-ui) (system-ui-family))
                          ((eq family :standard) (default-font-family))
                          (t nil)))
              (key (list name (round weight) (and italic t) settings stretch))
              (made (and name
                         (or (gethash key *feature-families*)
                             (setf (gethash key *feature-families*)
                                   (let ((alias (format nil "clairn features ~D"
                                                        (incf *feature-family-count*))))
                                     (if (eq (js:await (js:call (gfx) "featureFace" alias name
                                                                (round weight) style
                                                                (feature-settings-string features)
                                                                (not (stringp family))
                                                                (variations-string variations)
                                                                (decimal-string stretch)))
                                             t)
                                         alias
                                         :none)))))))
         (if (stringp made) made family)))
     families)))

(defun open-font (families size weight italic &optional features variations (stretch 100))
  "The FONT for the computed font-family FAMILIES at SIZE px.  FEATURES:
OpenType features to apply, a list of (tag . value) (font-feature-settings).
VARIATIONS: the axes of variable fonts to set, a list of (tag . value), the
last of a tag winning; a value of NIL is the default of the axis.
STRETCH: the font-stretch, a percentage (it chooses among the faces of a
web font and sets the wdth axis)."
  (let* ((size (coerce size 'double-float))
         (key (if (or features variations (/= stretch 100))
                  (list families size weight italic features variations stretch)
                  (list families size weight italic))))
    (or (gethash key *fonts*)
        (setf (gethash key *fonts*)
              (let* ((css (css-font-string (if (or features variations (/= stretch 100))
                                               (feature-families families weight italic features
                                                                 variations stretch)
                                               families)
                                           size weight italic))
                     (metrics (js:call (gfx) "metrics" css))
                     (number (lambda (i) (coerce (js:get metrics i) 'double-float))))
                (make-font :key key :families families :size size :weight weight
                           :italic italic
                           :ascent (fround (funcall number 0))
                           :descent (fround (funcall number 1))
                           :line-gap (funcall number 4)
                           :x-height (funcall number 2)
                           :cap-height (funcall number 5)
                           :space-width (funcall number 3)
                           :underline-offset (max 1d0 (fround (* size 0.1d0)))
                           :underline-thickness (max 1d0 (fround (/ size 16d0)))
                           :data (make-font-data :css css)))))))

(defun register-web-font (family octets weight-min weight-max italic
                          &optional ranges (size-adjust 1) weight-auto stretch)
  "Make the font file in OCTETS the font of FAMILY for the weights
WEIGHT-MIN..WEIGHT-MAX and the characters of RANGES (a list of (low . high)
code points; NIL: all), its glyphs and metrics scaled by SIZE-ADJUST.
WEIGHT-AUTO: the @font-face has no font-weight.  STRETCH: its font-stretch,
(min . max) percentages, or NIL when it has none.  True when the file could
be used."
  (let ((ok (js:await (js:call (gfx) "addFont" family (js:from-octets octets)
                               (cond (weight-auto "auto")
                                     ((= weight-min weight-max)
                                      (format nil "~D" weight-min))
                                     (t (format nil "~D ~D" weight-min weight-max)))
                               (if italic "italic" "normal")
                               (if ranges
                                   (format nil "~{U+~X-~X~^, ~}"
                                           (loop for (low . high) in ranges
                                                 collect low collect high))
                                   "U+0-10FFFF")
                               ;; (in hundredths of a percent)
                               (format nil "~D" (round (* 10000 size-adjust)))
                               (if stretch
                                   (format nil "~A ~A" (decimal-string (car stretch))
                                           (decimal-string (cdr stretch)))
                                   "")))))
    (when ok
      ;; what was measured before may have used another font for this family
      (clrhash *fonts*)
      (clrhash *feature-families*))
    ok))

(declaim (inline zero-width-code-p))
(defun zero-width-code-p (code)
  (or (< code 32) (= code #x200B) (= code #x200C) (= code #x200D) (= code #x2060)
      (= code #xFEFF) (= code #xAD) (<= #xFE00 code #xFE0F) (<= #x200E code #x200F)
      (<= #x202A code #x202E) (<= #x2066 code #x2069)))

(defun char-width (font char)
  (let ((code (char-code char))
        (data (font-data font)))
    (cond ((zero-width-code-p code) 0d0)
          ((gethash code (font-data-chars data)))
          (t (setf (gethash code (font-data-chars data))
                   (coerce (js:call (gfx) "measure" (font-data-css data) (string char))
                           'double-float))))))

(defun glyphs-differ-p (font other string)
  (eq (js:call (gfx) "glyphsDiffer" (font-data-css (font-data font))
               (font-data-css (font-data other)) string)
      t))

(defun text-width (font string &optional (start 0) (end (length string)))
  "The advance width in px of STRING[START,END) set in FONT."
  (declare (string string) (fixnum start end))
  (cond ((>= start end) 0d0)
        ((= (- end start) 1) (char-width font (char string start)))
        (t
         (let* ((data (font-data font))
                (text (subseq string start end))
                (table (font-data-strings data)))
           (or (gethash text table)
               (progn
                 (when (> (hash-table-count table) 20000) (clrhash table))
                 (setf (gethash text table)
                       (coerce (js:call (gfx) "measure" (font-data-css data) text)
                               'double-float))))))))

;;; ---- canvases

(defstruct (canvas (:constructor %make-canvas))
  (width 0 :type fixnum)
  (height 0 :type fixnum)
  context)                   ; the CanvasRenderingContext2D

(defun make-canvas (width height)
  (let ((width (max 1 width)) (height (max 1 height)))
    (%make-canvas :width width :height height
                  :context (js:call (gfx) "makeCanvas" width height))))

(defun canvas-pixels (canvas)
  (declare (ignore canvas))
  nil)

(defun canvas-clear (canvas r g b)
  (js:call (gfx) "clear" (canvas-context canvas) (canvas-width canvas) (canvas-height canvas)
           r g b)
  canvas)

(defun canvas-push-clip (canvas x y w h)
  (js:call (gfx) "clip" (canvas-context canvas) x y w h))

(defun canvas-pop-clip (canvas)
  (js:call (gfx) "unclip" (canvas-context canvas)))

(defun canvas-fill-rect (canvas x y w h r g b &optional (a 1))
  (js:call (gfx) "fillRect" (canvas-context canvas) x y w h r g b a)
  canvas)

(defun gradient-stops-vector (stops)
  "STOPS (a list of (position r g b a)) flattened into a vector."
  (let ((flat '()))
    (dolist (stop stops)
      (dolist (v stop) (push (if (integerp v) v (coerce v 'double-float)) flat)))
    (coerce (nreverse flat) 'vector)))

(defun canvas-fill-gradient (canvas x y w h angle stops)
  "STOPS: a list of (position r g b a)."
  (js:call (gfx) "gradient" (canvas-context canvas) x y w h angle
           (gradient-stops-vector stops))
  canvas)

(defun canvas-draw-text (canvas font string start end x baseline r g b &optional (a 1))
  (js:call (gfx) "drawText" (canvas-context canvas) (font-data-css (font-data font))
           (if (and (= start 0) (= end (length string))) string (subseq string start end))
           x baseline r g b a)
  canvas)

(defun canvas-stroke-text (canvas font string x baseline line-width join miter-limit)
  "Draw the outline of the glyphs of STRING in black, a line LINE-WIDTH
wide (JOIN: :miter, :round or :bevel); true when it is drawn."
  (js:call (gfx) "strokeText" (canvas-context canvas) (font-data-css (font-data font))
           string x baseline (coerce line-width 'double-float)
           (case join (:round "round") (:bevel "bevel") (t "miter"))
           (coerce miter-limit 'double-float))
  t)

(defun canvas-draw-image (canvas image x y w h)
  (js:call (gfx) "drawImage" (canvas-context canvas) (image-data image) x y w h)
  canvas)

(defun canvas-fill-rounded-rect (canvas x y w h radii r g b &optional (a 1) (blur 0d0)
                                                             inner)
  "Fill the rounded rectangle X,Y,W,H (RADII: top-left, top-right,
bottom-right, bottom-left).  BLUR > 0 makes the edge soft (for shadows).
INNER: (x y w h radii) of a rounded rectangle that is left out."
  (js:call (gfx) "fillRRect" (canvas-context canvas) x y w h
           (coerce radii 'vector) r g b a blur
           (and inner (vector (first inner) (second inner) (third inner) (fourth inner)
                              (coerce (fifth inner) 'vector))))
  canvas)

(defun canvas-fill-polygon (canvas points r g b &optional (a 1))
  "Fill the polygon POINTS (a list x0 y0 x1 y1 ..., closed, the nonzero
rule) with the color R,G,B at opacity A."
  (when (>= (length points) 6)
    (js:call (gfx) "fillPolygon" (canvas-context canvas)
             (map 'vector (lambda (v) (coerce v 'double-float)) points) r g b a))
  canvas)

(defun tiles-js-arguments (tiles)
  "TILES (kind tx ty tw th period-x period-y . data) as the helpers of
GFX take them: (values kind geometry stops image).  GEOMETRY: tx ty tw th
period-x period-y (0: not repeated), then angle (:linear), cx cy rx ry (:radial) or cx cy
angle (:conic), then 1 when the stops repeat."
  (destructuring-bind (kind tx ty tw th period-x period-y &rest data) tiles
    (let ((numbers (list tx ty tw th (or period-x 0) (or period-y 0))))
      (if (eq kind :image)
          (values "image" (map 'vector (lambda (v) (coerce v 'double-float)) numbers)
                  (vector) (image-data (first data)))
          (let* ((n (length data))
                 (stops (nth (- n 2) data)) (repeating (nth (- n 1) data)))
            (values (case kind (:linear "linear") (:radial "radial") (t "conic"))
                    (map 'vector (lambda (v) (coerce v 'double-float))
                         (append numbers (subseq data 0 (- n 2))
                                 (list (if repeating 1 0))))
                    (gradient-stops-vector stops)
                    nil))))))

(defun canvas-fill-gradient-tiles (canvas x y w h tiles)
  "Fill the rectangle with the gradient TILES: (kind tx ty tw th period-x
period-y . data), the first tile TX TY TW TH (repeated every PERIOD-X,
PERIOD-Y; NIL: not repeated) and DATA (angle stops
repeating) for KIND :linear, (cx cy rx ry stops repeating) for :radial
\(the center from the tile's corner), (cx cy angle stops repeating) for
:conic.  STOPS: a list of (position r g b a)."
  (multiple-value-bind (kind geometry stops) (tiles-js-arguments tiles)
    (when (plusp (length stops))
      (js:call (gfx) "gradientTiles" (canvas-context canvas) x y w h kind geometry stops)))
  canvas)

(defun canvas-push-layer (canvas x y w h radii opacity &optional mask)
  "What is drawn until CANVAS-POP-LAYER is clipped to the rounded
rectangle and drawn with OPACITY.  MASK: a list of groups whose alphas
are added, a group a list of layers (composite mode clip tiles) top
first: COMPOSITE the mask-composite operator, MODE :alpha or :luminance,
CLIP (x y w h) or NIL, TILES (kind tx ty tw th period-x period-y . data)
as CANVAS-FILL-GRADIENT-TILES takes them, or (image) for KIND :image;
NIL: transparent."
  (let ((context (canvas-context canvas)))
    ;; (bottom layer first)
    (loop for group in mask
          for g from 0
          do (dolist (layer (reverse group))
               (destructuring-bind (composite mode clip tiles) layer
                 (let ((clip (if clip
                                 (map 'vector (lambda (v) (coerce v 'double-float)) clip)
                                 (vector)))
                       (composite (ascii-downcase (symbol-name composite)))
                       (mode (ascii-downcase (symbol-name mode))))
                   (if tiles
                       (multiple-value-bind (kind geometry stops image)
                           (tiles-js-arguments tiles)
                         (js:call (gfx) "addMaskLayer" context g composite mode
                                  clip kind geometry stops image))
                       (js:call (gfx) "addMaskLayer" context g composite mode
                                clip "" (vector) (vector) nil))))))
    (js:call (gfx) "pushLayer" context x y w h
             (and radii (some #'plusp radii) (coerce radii 'vector)) opacity
             (and mask t)))
  canvas)

(defun canvas-pop-layer (canvas)
  (js:call (gfx) "popLayer" (canvas-context canvas)))

(defun canvas-draw-transformed (canvas a b c d e f x y w h function &optional homography)
  "Draw what FUNCTION draws through the matrix A B C D E F (the point x, y
goes to a x + c y + e, b x + d y + f), or, when HOMOGRAPHY is given,
through that 3x3 matrix (a row-major vector of 9).  What it draws lies in
the rectangle X Y W H.  FUNCTION is called with a canvas, an offset dx dy
that it adds to its coordinates, and a zoom by which it then multiplies
them."
  (when homography
    ;; drawn on a transparent canvas, then put down in small triangles,
    ;; each through the matrix that is affine on it
    (let* ((x0 (floor x)) (y0 (floor y))
           (lw (- (ceiling (+ x w)) x0)) (lh (- (ceiling (+ y h)) y0)))
      (when (and (plusp lw) (plusp lh) (<= (* lw lh) (* 4096 4096)))
        (let* ((zoom (if (<= (* lw lh) (* 2048 2048)) 2 1))
               (group (make-canvas (* zoom lw) (* zoom lh))))
          (js:call (gfx) "clearAll" (canvas-context group))
          (funcall function group (- x0) (- y0) (coerce zoom 'double-float))
          (js:call (gfx) "drawProjected" (canvas-context canvas) (canvas-context group)
                   x0 y0 lw lh zoom (coerce homography 'vector))))
      (return-from canvas-draw-transformed canvas)))
  (js:call (gfx) "transform" (canvas-context canvas) a b c d e f)
  (funcall function canvas 0d0 0d0)
  (js:call (gfx) "unclip" (canvas-context canvas))
  canvas)

(defun canvas-fill-mask (canvas image x y w h r g b &optional (a 1))
  "Fill the rectangle with the color where IMAGE (scaled to it) is opaque."
  (js:call (gfx) "fillMask" (canvas-context canvas) (image-data image) x y w h r g b a)
  canvas)

(defun decode-svg (octets width height)
  "Rasterize the SVG document in OCTETS at WIDTH x HEIGHT px."
  (let ((bitmap (handler-case
                 (js:await (js:call (gfx) "decodeSvg" (js:from-octets octets) width height)) (error () nil))))
    (and bitmap (js:js-value-p bitmap)
         (make-image :width (js:get bitmap "width") :height (js:get bitmap "height")
                     :data bitmap))))

(defun canvas-save-png (canvas path &optional (height (canvas-height canvas)))
  (js:await (js:call (gfx) "savePng" (canvas-context canvas) (namestring path)
                     (min height (canvas-height canvas))))
  path)

(defun canvas-keeps-pixels-p (canvas)
  "True when what is drawn on CANVAS stays in its pixels until drawn over
\(a frame may draw again only what changed).  (Not relied on here.)"
  (declare (ignore canvas))
  nil)

;;; ---- pixels for the 2D context of <canvas> (clairn/canvas)

(defun canvas-coverage (canvas)
  "How dark each pixel of CANVAS is (255 - blue): what was drawn in black
on white, as coverage octets."
  (js:to-octets (js:call (gfx) "coverage" (canvas-context canvas))))

(defun image-rgba-octets (image)
  "The pixels of IMAGE as RGBA octets (not premultiplied), or NIL."
  (handler-case (js:to-octets (js:call (gfx) "imageRgba" (image-data image)))
    (error () nil)))

(defun make-image-from-rgba (width height octets)
  "An IMAGE of the RGBA octets (not premultiplied) WIDTH x HEIGHT."
  (make-image :width width :height height
              :data (js:call (gfx) "rgbaImage" width height (js:from-octets octets))))

;;; ---- images

(defun decode-image (octets)
  "Decode the image file in OCTETS.  An IMAGE whose data is an ImageBitmap
of the host, or NIL when it cannot be decoded (see LAZY-DECODED-IMAGE)."
  (or (lazy-decoded-image octets #'decode-image-now
                          (lambda (w h)
                            (make-image-data-from-rgba
                             w h (make-array (* 4 w h) :element-type '(unsigned-byte 8)
                                                       :initial-element 0))))
      (decode-image-now octets)))

(defun make-image-data-from-rgba (width height octets)
  (js:call (gfx) "rgbaImage" width height (js:from-octets octets)))

(defun decode-image-now (octets)
  (when (plusp (length octets))
    (let ((bitmap (handler-case
                   (js:await (js:call (gfx) "decode" (js:from-octets octets))) (error () nil))))
      (and bitmap (js:js-value-p bitmap)
           (make-image :width (js:get bitmap "width") :height (js:get bitmap "height")
                       :data bitmap)))))

(defun run-shell-command (program &rest args)
  (declare (ignore program args))
  "")

;;; ---- the window: the page of the Electron shell with its <canvas>

(defvar *tick-function* nil "Called with a delay in ms to deliver a (:tick) later.")

(defun schedule-tick (delay-ms)
  "Have the window's handler called with (:tick) in DELAY-MS (or earlier)."
  (when *tick-function* (funcall *tick-function* delay-ms)))

(defun events-pending-p ()
  "NIL: the page of the Electron shell gives the events one at a time,
each drawn."
  nil)

(defun set-window-title (title &optional window)
  (declare (ignore window))
  (let ((host (host)))
    (when host (js:call host "setTitle" title))))

(defparameter *dom-code-characters*
  '(("Minus" . "-") ("Equal" . "=") ("BracketLeft" . "[") ("BracketRight" . "]")
    ("Backslash" . "\\") ("Semicolon" . ";") ("Quote" . "'") ("Comma" . ",")
    ("Period" . ".") ("Slash" . "/") ("Backquote" . "`") ("IntlRo" . "\\")
    ("IntlYen" . "\\") ("NumpadAdd" . "+") ("NumpadSubtract" . "-")
    ("NumpadMultiply" . "*") ("NumpadDivide" . "/") ("NumpadDecimal" . "."))
  "The character of a key without Shift, for the `code` of a DOM keyboard
event (a US keyboard; the digits are below).")

(defun dom-code-character (code)
  "The character that the key CODE (a DOM `code`) types without Shift, as a
string, or NIL."
  (cond ((not (stringp code)) nil)
        ((and (= (length code) 6) (string= code "Digit" :end1 5) (digit-char-p (char code 5)))
         (subseq code 5))
        ((and (= (length code) 7) (string= code "Numpad" :end1 6) (digit-char-p (char code 6)))
         (subseq code 6))
        (t (cdr (assoc code *dom-code-characters* :test #'string=)))))

(defun dom-key-name (key &optional code shift)
  "The keyword for the `key` of a DOM keyboard event, or NIL: the names of
SDL-KEY-NAME.  A key that types a character is named by that character
without Shift (:A, :|1|, :|,|): with SHIFT the character comes from CODE
(the event's `code`) when it is known, as `key` has Shift applied."
  (flet ((printable-p (key)
           (and (= (length key) 1) (< 32 (char-code (char key 0)) 127))))
    (cond ((string= key "Enter") :return) ((string= key "Escape") :escape)
          ((string= key "Backspace") :backspace) ((string= key "Tab") :tab)
          ((string= key " ") :space) ((string= key "Delete") :delete)
          ((string= key "ArrowLeft") :left) ((string= key "ArrowRight") :right)
          ((string= key "ArrowUp") :up) ((string= key "ArrowDown") :down)
          ((string= key "PageUp") :page-up) ((string= key "PageDown") :page-down)
          ((string= key "Home") :home) ((string= key "End") :end)
          ;; (F1 to F12)
          ((and (<= 2 (length key) 3) (char= (char key 0) #\F)
                (every #'digit-char-p (subseq key 1))
                (<= 1 (parse-integer key :start 1) 12))
           (intern key :keyword))
          ((and (printable-p key) (alpha-char-p (char key 0)))
           (intern (string (char-upcase (char key 0))) :keyword))
          ((and (printable-p key) (not shift)) (intern key :keyword))
          ;; (with Shift, or a character outside ASCII (as Alt types on some
          ;; systems): the key's own character)
          ((dom-code-character code) (intern (dom-code-character code) :keyword))
          ((printable-p key) (intern key :keyword))
          (t nil))))

(defvar *clipboard* "" "The clipboard without the Electron shell.")

(defun clipboard-text ()
  "The text on the clipboard: the system's in the Electron shell."
  (let* ((host (host))
         (text (and host (js:call host "readClipboard"))))
    (if (stringp text) text *clipboard*)))

(defun set-clipboard-text (text)
  (setf *clipboard* text)
  (let ((host (host)))
    (when host (js:call host "writeClipboard" text)))
  text)

(defun platform-button (button)
  "The button number of the window events (1 left, 2 middle, 3 right, 4
back, 5 forward) for the DOM's (0 left, 1 middle, 2 right, 3 back, 4 forward)."
  (case button (0 1) (1 2) (2 3) (3 4) (4 5) (t 1)))

(defun modifiers (e)
  "The modifier keys of the DOM event E: (ctrl shift alt meta)."
  (list (and (js:get e "ctrlKey") t) (and (js:get e "shiftKey") t)
        (and (js:get e "altKey") t) (and (js:get e "metaKey") t)))

(defun window-open-p ()
  "(the window of the Electron shell: no size, icon or dialog of its own here)"
  nil)

(defun set-window-size (width height &optional window)
  "(the window of the Electron shell keeps its size)"
  (declare (ignore width height window))
  nil)

(defun set-window-minimum-size (width height &optional window)
  (declare (ignore width height window))
  nil)

(defun set-window-icon (octets &optional window)
  (declare (ignore octets window))
  nil)

(defvar *pointer-shape* :default "The shape of the pointer now.")

(defun set-pointer-shape (shape)
  "Show the pointer with SHAPE (a keyword named as a value of the CSS
cursor property): the cursor of the shell's canvas."
  (let ((host (host)))
    (when (and host (not (eq shape *pointer-shape*)))
      (setf *pointer-shape* shape)
      (let ((screen (js:get host "screen")))
        (when (js:js-value-p screen)
          (js:set (js:get screen "style") "cursor" (string-downcase (symbol-name shape)))))))
  shape)

(defun set-text-input-area (x y w h)
  "(the Electron shell: its page places the input method itself)"
  (declare (ignore x y w h))
  nil)

(defun clear-text-composition ()
  nil)

(defun show-message-box (title message buttons &key type default cancel)
  "(the Electron shell shows no message box here: NIL)"
  (declare (ignore title message buttons type default cancel))
  (values nil "no message box in the Electron shell"))

(defun set-application-metadata (&key id name)
  "(the Electron shell names its window itself)"
  (declare (ignore id name))
  nil)

(defun set-window-class (id)
  (declare (ignore id))
  nil)

(defun show-file-dialog (kind continuation &key title filters location many window)
  "(the Electron shell has no dialog here: NIL, CONTINUATION is not called)"
  (declare (ignore kind continuation title filters location many window))
  nil)

;;; (the Electron shell has one window: no other is opened here)

(defstruct (os-window (:constructor nil)))

(defun open-window (handler &key title width height x y parent popup confirm-close)
  "(the Electron shell has one window: NIL)"
  (declare (ignore handler title width height x y parent popup confirm-close))
  nil)

(defun close-window (&optional window)
  (declare (ignore window))
  nil)

(defun raise-window (&optional window)
  (declare (ignore window))
  nil)

(defun post-window-event (window event)
  (declare (ignore window event))
  nil)

(defun main-window () nil)

(defun focused-os-window () nil)

(defun window-position (&optional window)
  (declare (ignore window))
  nil)

(defun set-window-position (x y &optional window)
  (declare (ignore x y window))
  nil)

(defun window-fullscreen-p (&optional window)
  (declare (ignore window))
  nil)

(defun set-window-fullscreen (fullscreen &optional window)
  (declare (ignore fullscreen window))
  nil)

(defun current-window () nil)

(defun run-window (handler &key (title "Clairn") (width 1280) (height 800) confirm-close)
  "Show the window of the Electron shell and call HANDLER with each event
and the canvas to draw on: (funcall handler event canvas).  The first
event is (:init).  When HANDLER returns :QUIT the window closes.  Returns
when the window is closed.  (CONFIRM-CLOSE: the shell closes its window
without asking.)"
  (declare (ignorable width height confirm-close))
  (let* ((host (or (host) (error "RUN-WINDOW needs the Electron shell (scripts/clairn-clysm open)")))
         (window (js:global "window"))
         (screen (js:get host "screen"))
         (canvas nil)
         (busy nil)
         (pending '())
         (close (js:eval "(() => { let r; const p = new Promise((res) => { r = res; }); p.resolve = r; return p; })()")))
    (set-window-title title)
    (labels ((fit ()
               (let ((w (js:get window "innerWidth")) (h (js:get window "innerHeight"))
                     (scale (js:get window "devicePixelRatio")))
                 (setf canvas (%make-canvas
                               :width (round w) :height (round h)
                               :context (js:call (gfx) "screenCanvas" screen (round w) (round h)
                                                 (or scale 1))))))
             (dispatch (event)
               ;; events that arrive while one is handled (it may wait for
               ;; the network) are handled afterwards, in order
               (if busy
                   (setf pending (append pending (list event)))
                   (progn
                     (setf busy t)
                     (unwind-protect
                          (loop
                            (let ((result (funcall handler event canvas)))
                              (when (eq result :quit)
                                (js:call close "resolve" nil)
                                (return)))
                            (if pending
                                (setf event (pop pending))
                                (return)))
                       (setf busy nil)
                       (js:call host "idle")))))
             (listen (target type function)
               (js:call target "addEventListener" type (js:async-function function)
                        (js:object "passive" nil))))
      (fit)
      (listen window "resize"
              (lambda (e) (declare (ignore e))
                (fit)
                (dispatch (list :resize (canvas-width canvas) (canvas-height canvas)))
                nil))
      (listen window "wheel"
              (lambda (e)
                ;; (with Ctrl it zooms, not the shell)
                (when (js:get e "ctrlKey") (js:call e "preventDefault"))
                (dispatch (list :wheel (js:get e "deltaX") (js:get e "deltaY")
                                (and (js:get e "ctrlKey") t)))
                nil))
      (listen window "mousemove"
              (lambda (e)
                (unless busy
                  (dispatch (list* :mouse-move (js:get e "clientX") (js:get e "clientY")
                                   (modifiers e))))
                nil))
      (listen window "mousedown"
              (lambda (e)
                (let ((count (js:get e "detail")))
                  (dispatch (list* :mouse-down (js:get e "clientX") (js:get e "clientY")
                                   (platform-button (js:get e "button"))
                                   (if (and (integerp count) (plusp count)) count 1)
                                   (modifiers e))))
                nil))
      (listen window "mouseup"
              (lambda (e)
                (dispatch (list* :mouse-up (js:get e "clientX") (js:get e "clientY")
                                 (platform-button (js:get e "button"))
                                 (modifiers e)))
                nil))
      ;; (the shell's own menu does not open: the page gets the right button)
      (listen window "contextmenu"
              (lambda (e) (js:call e "preventDefault") nil))
      (listen window "keydown"
              (lambda (e)
                (let* ((key (js:get e "key"))
                       (code (js:get e "code"))
                       (name (dom-key-name key (and (stringp code) code)
                                           (js:get e "shiftKey")))
                       (ctrl (js:get e "ctrlKey")) (alt (js:get e "altKey")))
                  (cond ((and (= (length key) 1) (not ctrl) (not alt)
                              (not (string= key " ")))
                         (dispatch (list :text key)))
                        (name
                         (js:call e "preventDefault")
                         (dispatch (list :key name (and ctrl t) (and alt t)
                                         (and (js:get e "shiftKey") t))))))
                nil))
      ;; (set globally: listeners run as computations of their own)
      (let ((tick (js:async-function (lambda () (dispatch '(:tick)) nil)))
             (set-timeout (js:global "setTimeout")))
        (setf *tick-function* (lambda (ms) (js:funcall set-timeout tick (max 0 ms)))
              *wake-window* (lambda () (js:funcall set-timeout tick 0)))
        (dispatch '(:init))
        (js:await close)
        (setf *tick-function* nil *wake-window* nil))
      nil)))

(defun image-decoder-available-p ()
  "True: the host decodes images and SVG."
  t)

(defun svg-use-supported-p ()
  "True: the host's SVG renderer follows <use>."
  t)

(defun svg-text-supported-p ()
  "True: the host's SVG renderer draws <text>."
  t)

(defun svg-marker-supported-p ()
  "True: the host's SVG renderer draws markers."
  t)

(defun svg-image-supported-p ()
  "True: the host's SVG renderer draws <image>."
  t)

(defun svg-filter-supported-p ()
  "True: the host's SVG renderer applies filters."
  t)

(defun svg-clip-supported-p ()
  "True: the host's SVG renderer follows clip-path."
  t)

(defun text-control-width (font size)
  "The content width in px of a one-line text field that shows SIZE
characters of FONT."
  (let ((width (js:call (gfx) "controlWidth" (font-data-css (font-data font)) size)))
    (if (and (realp width) (plusp width))
        (coerce width 'double-float)
        (* (font-size font) (+ (* size 0.6d0) 1.275d0)))))

(defun text-area-width (font cols)
  "The content width in px of a textarea of COLS columns of FONT (with the
room of a scroll bar)."
  (let ((width (js:call (gfx) "areaWidth" (font-data-css (font-data font)) cols)))
    (if (and (realp width) (plusp width))
        (coerce width 'double-float)
        (+ (* (font-size font) cols 0.5d0) 15d0))))

(defun text-extent (font string &optional (start 0) (end (length string)))
  "How far the glyphs of STRING[START,END) reach above and below the
baseline (more than the font's own ascent and descent when fallback fonts
draw them)."
  (let ((result (js:call (gfx) "extent" (font-data-css (font-data font))
                         (subseq string start end))))
    (if (and result (js:js-value-p result))
        (values (max (font-ascent font) (coerce (js:get result 0) 'double-float))
                (max (font-descent font) (coerce (js:get result 1) 'double-float)))
        (values (font-ascent font) (font-descent font)))))

;;; Sound: not played on clysm yet (no output opens; media play silently,
;;; timed by the clock).

(defun open-audio-output (rate channels)
  (declare (ignore rate channels))
  nil)

(defun audio-output-write (output pcm count)
  (declare (ignore pcm count))
  output)

(defun audio-output-queued (output)
  (declare (ignore output))
  0)

(defun set-audio-output-gain (output gain)
  (declare (ignore gain))
  output)

(defun close-audio-output (output)
  (declare (ignore output))
  nil)
