#!/usr/bin/env python3
"""Is the page readable?  scripts/check-readable.py URL [sbcl|clysm] [--js] [--ignore-css=SELECTOR]

Compares what Clairn shows (the `shown` command: text, images and links of
the display list) with Chrome:
  text     every word of Chrome's document.body.innerText is shown
  overlap  no two pieces of text are drawn over each other
  hidden   no text is cut off by a clip or lies outside the page
  images   as many images are drawn as Chrome has loaded and displays
  links    as many links have a box as in Chrome
Exits 0 when all of them hold (within small tolerances)."""
import json, os, re, subprocess, sys, collections

here = os.path.dirname(os.path.abspath(__file__))
args = [a for a in sys.argv[1:] if not a.startswith('--')]
url = args[0]
impl = args[1] if len(args) > 1 else 'sbcl'
js = '--js' in sys.argv
if '://' not in url:
    url = 'file://' + os.path.abspath(url)

def words(text):
    # a word: a run of letters/digits; each CJK character is a word
    out = []
    for m in re.finditer(r'[々-〇぀-ヿ㐀-鿿豈-﫿ｦ-ﾟ]|[^\W_々-〇぀-ヿ㐀-鿿豈-﫿ｦ-ﾟ]+', text):
        out.append(m.group(0).lower())
    return out

shown = subprocess.run([os.path.join(here, 'clairn-' + impl), 'shown', url] + ([] if js else ['--nojs']),
                       capture_output=True, text=True, timeout=180)
texts, images, links, page, clamped = [], [], [], (0, 0), []
for line in shown.stdout.splitlines():
    kind, _, rest = line.partition(' ')
    if kind == 'page':
        page = tuple(int(v) for v in rest.split())
    elif kind == 'text':
        x, y, w, h, vis, s = rest.split(' ', 5)
        texts.append((int(x), int(y), int(w), int(h), int(vis), s))
    elif kind == 'clamped':
        clamped.append(rest)
    elif kind == 'image':
        images.append(tuple(int(v) for v in rest.split()))
    elif kind == 'link':
        links.append(rest)
if not page[0]:
    print('clairn failed:', shown.stderr[-400:])
    sys.exit(2)

# The text that Chrome shows: the text nodes that have boxes, are not
# clipped to nothing by an ancestor (text for screen readers, collapsed
# menus), not moved off the page and not an unselected <option>.  (Nothing
# is removed from the page: scripts may react to that.)
ignore_css = next((a.split('=', 1)[1] for a in sys.argv if a.startswith('--ignore-css=')), '')
expr = 'window.__IGNORE = %s;\n' % json.dumps(ignore_css) + '''window.__visibleText = (() => {
  const IGNORE = window.__IGNORE;
  const out = []; let lastBlock = null;
  const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
  const range = document.createRange();
  const clipped = new Map();
  const isClipped = (e) => {
    if (!e || e === document.documentElement) return false;
    if (clipped.has(e)) return clipped.get(e);
    const r = e.getBoundingClientRect(), c = getComputedStyle(e);
    const v = ((r.width <= 1.5 || r.height <= 1.5) && c.overflowX !== 'visible' && c.display !== 'inline') ||
              (c.position === 'absolute' && (r.right < -500 || r.bottom + scrollY < -500)) ||
              (e.localName === 'option' && !e.selected && !(e.closest('select') || {}).multiple) ||
              Number(c.opacity) === 0 ||
              isClipped(e.parentElement);
    clipped.set(e, v);
    return v;
  };
  for (let n; (n = walker.nextNode());) {
    const e = n.parentElement;
    if (!e) continue;
    if (IGNORE && e.closest(IGNORE)) continue;       // (advertisements: other ones on every load)
    if (!n.data.trim()) { out.push(' '); continue; }   // (white space between two elements)
    range.selectNodeContents(n);
    if (![...range.getClientRects()].some((r) => r.width > 0 && r.height > 0)) continue;
    // (checkVisibility: not inside content-visibility: hidden, such as a closed <details>)
    if (!e.checkVisibility() || getComputedStyle(e).visibility !== 'visible' || isClipped(e)) continue;
    let block = e;
    while (block && /^(inline|contents)$/.test(getComputedStyle(block).display)) block = block.parentElement;
    out.push((block === lastBlock ? '' : '\\n') + n.data);
    lastBlock = block;
  }
  return out.join('');
})(),
JSON.stringify({
  text: window.__visibleText,
  images: [...document.images].filter((i) => i.naturalWidth > 0 && i.getClientRects().length > 0 && i.getBoundingClientRect().width > 0).length,
  links: [...document.querySelectorAll('a[href]')].filter((a) => { const r = a.getBoundingClientRect(); return r.width > 0 && r.height > 0 && a.checkVisibility(); }).length,
  height: document.documentElement.scrollHeight })'''
chrome = subprocess.run(['node', os.path.join(here, 'chrome-ref.mjs'), 'eval', url, expr] +
                        ([] if js else ['--nojs']), capture_output=True, text=True, timeout=120)
ref = json.loads(chrome.stdout)

# pieces of text that touch on a line are one run of characters (a word may
# be cut where an element starts)
ordered = sorted(texts, key=lambda t: (t[1] + t[3] // 2, t[0]))
runs, previous = [], None
# (text that is clipped away entirely is not shown: text for screen readers)
ordered = [t for t in ordered if t[4] > 0]
for t in ordered:
    if previous and abs((t[1] + t[3] / 2) - (previous[1] + previous[3] / 2)) < max(t[3], previous[3]) / 2 \
       and abs(t[0] - (previous[0] + previous[2])) <= 1.5:
        runs[-1] += t[5]
    else:
        runs.append(t[5])
    previous = t
ours = collections.Counter(w for r in runs for w in words(r))
# text that a line clamp cuts off is in Chrome's innerText: count it as shown
ours = ours | (ours + collections.Counter(w for c in clamped for w in words(c)))
theirs = collections.Counter(words(ref['text']))
missing = theirs - ours
total = sum(theirs.values())
covered = total - sum(missing.values())

# overlap: two text rectangles that share more than 60% of the smaller one
overlaps = 0
texts = [t for t in texts if t[4] > 0]
texts.sort(key=lambda t: t[1])
for i, a in enumerate(texts):
    for b in texts[i + 1:]:
        if b[1] >= a[1] + a[3]:
            break
        ix = min(a[0] + a[2], b[0] + b[2]) - max(a[0], b[0])
        iy = min(a[1] + a[3], b[1] + b[3]) - max(a[1], b[1])
        if ix > 0 and iy > 0:
            small = min(a[2] * a[3], b[2] * b[3])
            if small > 0 and ix * iy > 0.6 * small:
                overlaps += 1
                if overlaps <= 5:
                    print('  overlap:', a[5][:30], '|', b[5][:30], '@', a[:4], b[:4])

hidden = [t for t in texts if t[4] < 60 or t[0] + t[2] < 0 or t[1] + t[3] < 0 or t[0] > page[0] + 2]
for t in hidden[:5]:
    print('  hidden:', t[5][:40], t[:5])

ok = True
def report(name, good, detail):
    global ok
    ok = ok and good
    print('%-8s %s  %s' % (name, 'ok  ' if good else 'FAIL', detail))

# (with scripts, the two loads do not carry exactly the same articles)
report('text', total == 0 or covered >= (0.97 if js else 0.985) * total,
       '%d of %d words shown (%.1f%%)%s' % (covered, total, 100.0 * covered / max(total, 1),
                                            '' if not missing else '; missing e.g. ' + ' '.join(list(missing)[:8])))
report('overlap', overlaps <= max(2, len(texts) // 200), '%d overlapping pairs among %d texts' % (overlaps, len(texts)))
report('hidden', len(hidden) <= max(2, len(texts) // 100), '%d texts cut off or outside' % len(hidden))
report('images', len(images) >= ref['images'] * 0.9 - 1, '%d drawn, Chrome displays %d' % (len(images), ref['images']))
# With scripts, a page is not the same on every load: advertisements that the
# (headless) reference Chrome is not served add links and height to ours.
report('links', (len(links) >= ref['links'] * 0.95 - 2 and len(links) <= ref['links'] * 1.3 + 2) if js
       else abs(len(links) - ref['links']) <= max(2, ref['links'] * 0.05),
       '%d with a box, Chrome %d' % (len(links), ref['links']))
report('height', (0.9 * ref['height'] - 40 <= page[1] <= 1.4 * ref['height'] + 40) if js
       else abs(page[1] - ref['height']) <= max(40, 0.1 * ref['height']),
       'page height %d, Chrome %d' % (page[1], ref['height']))
sys.exit(0 if ok else 1)
