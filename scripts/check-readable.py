#!/usr/bin/env python3
"""Is the page readable?  scripts/check-readable.py URL [sbcl|clysm] [--js]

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

# (the contents of a closed <details> are not shown, though Chrome lays them out)
expr = '''document.querySelectorAll('details:not([open]) > :not(summary)').forEach((e) => e.remove()),
JSON.stringify({
  text: document.body.innerText,
  images: [...document.images].filter((i) => i.naturalWidth > 0 && i.getClientRects().length > 0 && i.getBoundingClientRect().width > 0).length,
  links: [...document.querySelectorAll('a[href]')].filter((a) => { const r = a.getBoundingClientRect(); return r.width > 0 && r.height > 0; }).length,
  height: document.documentElement.scrollHeight })'''
chrome = subprocess.run(['node', os.path.join(here, 'chrome-ref.mjs'), 'eval', url, expr] +
                        ([] if js else ['--nojs']), capture_output=True, text=True, timeout=120)
ref = json.loads(chrome.stdout)

# pieces of text that touch on a line are one run of characters (a word may
# be cut where an element starts)
ordered = sorted(texts, key=lambda t: (t[1] + t[3] // 2, t[0]))
runs, previous = [], None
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

report('text', total == 0 or covered >= 0.985 * total,
       '%d of %d words shown (%.1f%%)%s' % (covered, total, 100.0 * covered / max(total, 1),
                                            '' if not missing else '; missing e.g. ' + ' '.join(list(missing)[:8])))
report('overlap', overlaps <= max(2, len(texts) // 200), '%d overlapping pairs among %d texts' % (overlaps, len(texts)))
report('hidden', len(hidden) <= max(2, len(texts) // 100), '%d texts cut off or outside' % len(hidden))
report('images', len(images) >= ref['images'] * 0.9 - 1, '%d drawn, Chrome displays %d' % (len(images), ref['images']))
report('links', abs(len(links) - ref['links']) <= max(2, ref['links'] * 0.05), '%d with a box, Chrome %d' % (len(links), ref['links']))
report('height', abs(page[1] - ref['height']) <= max(40, 0.1 * ref['height']), 'page height %d, Chrome %d' % (page[1], ref['height']))
sys.exit(0 if ok else 1)
