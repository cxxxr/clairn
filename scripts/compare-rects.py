#!/usr/bin/env python3
"""Compare layout: scripts/compare-rects.py OURS.jsonl CHROME.jsonl [TOLERANCE] [-v] [--relative] [--ignore=REGEX]

Both files have one JSON object per element in tree order with x, y, w, h
(the output of `clairn rects URL` and `scripts/chrome-ref.mjs rects URL`).
When the two trees differ (pages that scripts build), the elements are
paired by aligning the two sequences of element names.  With --relative
an element also agrees when it is as far below the element before it as
in Chrome (for pages whose content differs from load to load).
An element agrees when each of the four numbers is within TOLERANCE px
(default 2) or 2 %."""
import json, sys

ours = [json.loads(l) for l in open(sys.argv[1]) if l.startswith('{')]
chrome = [json.loads(l) for l in open(sys.argv[2]) if l.startswith('{')]
args = [a for a in sys.argv[3:] if not a.startswith('-')]
tol = float(args[0]) if args else 2.0
verbose = '-v' in sys.argv
relative = '--relative' in sys.argv
previous = None

pairs = list(zip(ours, chrome))
if len(ours) != len(chrome) or any(o['el'] != c['el'] for o, c in pairs):
    # the trees differ (scripts built them): compare the elements that an
    # alignment of the two sequences of element names pairs up
    import difflib
    matcher = difflib.SequenceMatcher(None, [o['el'] for o in ours],
                                      [c['el'] for c in chrome], autojunk=False)
    pairs = []
    for a, b, size in matcher.get_matching_blocks():
        pairs.extend((ours[a + k], chrome[b + k]) for k in range(size))
    print('element counts: ours %d, chrome %d, %d aligned' % (len(ours), len(chrome), len(pairs)))
n = bad = 0
shown = 0
# the insides of an <svg> are drawn by a rasterizer: they have no boxes
SVG = {'path', 'g', 'circle', 'rect', 'use', 'defs', 'line', 'polygon', 'polyline', 'ellipse',
       'symbol', 'clippath', 'mask', 'lineargradient', 'radialgradient', 'stop', 'title',
       'desc', 'text', 'tspan', 'image', 'pattern', 'filter', 'animate', 'animatetransform',
       'fegaussianblur', 'feoffset', 'feblend', 'fecolormatrix', 'foreignobject', 'style',
       'metadata', 'marker', 'switch', 'femerge', 'femergenode', 'feflood', 'fecomposite'}
# --ignore=REGEX: the elements whose name matches, and what is inside them,
# are not compared (advertisements, which differ from load to load)
import re
ignore = next((re.compile(a.split('=', 1)[1]) for a in sys.argv if a.startswith('--ignore=')), None)
ignored_depth = None
ignored = 0
for o, c in pairs:
    if ignore and 'd' in o:
        if ignored_depth is not None and o['d'] > ignored_depth:
            ignored += 1
            continue
        ignored_depth = None
        if ignore.search(o['el']):
            ignored_depth = o['d']
            ignored += 1
            continue
    if o['el'].split('.')[0].split('#')[0].lower() in SVG:
        continue
    if c['w'] == 0 and c['h'] == 0 and o['w'] == 0 and o['h'] == 0:
        continue
    n += 1
    def close(a, b):
        return abs(a - b) <= tol or abs(a - b) <= 0.02 * max(abs(a), abs(b))
    ok = all(close(o[k], c[k]) for k in 'xywh')
    if not ok and relative and previous:
        # the same place relative to the element before it: content above
        # that differs between two loads (advertisements) only shifts it
        ok = (all(close(o[k], c[k]) for k in 'xwh')
              and close(o['y'] - previous[0]['y'], c['y'] - previous[1]['y']))
    previous = (o, c)
    if not ok:
        bad += 1
        if verbose or shown < 40:
            shown += 1
            print('%4d %-34s ours %8.1f %8.1f %8.1f %8.1f   chrome %8.1f %8.1f %8.1f %8.1f' % (
                o['i'], o['el'][:34], o['x'], o['y'], o['w'], o['h'], c['x'], c['y'], c['w'], c['h']))
if ignored:
    print('%d elements ignored' % ignored)
print('%d boxes compared, %d differ (%.1f%% agree)' % (n, bad, 100.0 * (n - bad) / max(n, 1)))
sys.exit(1 if bad else 0)
