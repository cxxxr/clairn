#!/usr/bin/env python3
"""Compare layout: scripts/compare-rects.py OURS.jsonl CHROME.jsonl [TOLERANCE] [-v]

Both files have one JSON object per element in tree order with x, y, w, h
(the output of `clairn rects URL` and `scripts/chrome-ref.mjs rects URL`).
An element agrees when each of the four numbers is within TOLERANCE px
(default 2) or 2 %."""
import json, sys

ours = [json.loads(l) for l in open(sys.argv[1]) if l.startswith('{')]
chrome = [json.loads(l) for l in open(sys.argv[2]) if l.startswith('{')]
args = [a for a in sys.argv[3:] if not a.startswith('-')]
tol = float(args[0]) if args else 2.0
verbose = '-v' in sys.argv

if len(ours) != len(chrome):
    print('element counts differ: ours %d, chrome %d' % (len(ours), len(chrome)))
n = bad = 0
shown = 0
for o, c in zip(ours, chrome):
    if o['el'] != c['el']:
        print('element %d differs: ours %s, chrome %s' % (o['i'], o['el'], c['el']))
        break
    if c['w'] == 0 and c['h'] == 0 and o['w'] == 0 and o['h'] == 0:
        continue
    n += 1
    def close(a, b):
        return abs(a - b) <= tol or abs(a - b) <= 0.02 * max(abs(a), abs(b))
    if not all(close(o[k], c[k]) for k in 'xywh'):
        bad += 1
        if verbose or shown < 40:
            shown += 1
            print('%4d %-34s ours %8.1f %8.1f %8.1f %8.1f   chrome %8.1f %8.1f %8.1f %8.1f' % (
                o['i'], o['el'][:34], o['x'], o['y'], o['w'], o['h'], c['x'], c['y'], c['w'], c['h']))
print('%d boxes compared, %d differ (%.1f%% agree)' % (n, bad, 100.0 * (n - bad) / max(n, 1)))
sys.exit(1 if bad else 0)
