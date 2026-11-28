#!/usr/bin/env python3
"""Compare computed styles: scripts/compare-styles.py OURS.jsonl CHROME.jsonl

Both files have one JSON object per element, in tree order (the output of
`clairn style URL` and of `scripts/chrome-ref.mjs styles URL`).  Values that
getComputedStyle reports as used values (width, height, auto margins,
percentages) are not compared."""
import json, sys, re

ours = [json.loads(l) for l in open(sys.argv[1]) if l.startswith('{')]
chrome = [json.loads(l) for l in open(sys.argv[2]) if l.startswith('{')]
verbose = len(sys.argv) > 3

def norm(prop, v):
    v = v.strip()
    if prop in ('letter-spacing',) and v == 'normal':
        return '0px'
    m = re.fullmatch(r'(-?[\d.]+)px', v)
    if m:
        return '%gpx' % round(float(m.group(1)), 2)
    return v

def comparable(prop, o, c):
    if prop in ('width', 'height'):
        return False
    if prop.startswith('margin-') or prop.startswith('padding-') or prop in ('text-indent',):
        if o == 'auto' or '%' in o or 'calc' in o:
            return False
    if prop in ('min-width', 'min-height', 'max-width', 'max-height', 'vertical-align') and ('%' in o or 'calc' in o):
        return o == c or False
    if prop == 'font-family' and o in ('serif',) and c.startswith('"'):
        return False
    return True

if len(ours) != len(chrome):
    print('element counts differ: ours %d, chrome %d' % (len(ours), len(chrome)))
elements = checked = bad = 0
badprops = {}
for o, c in zip(ours, chrome):
    if o['el'] != c['el']:
        print('element %d differs: ours %s, chrome %s' % (o['i'], o['el'], c['el']))
        break
    if len(o) <= 2:
        continue          # inside display:none: no style computed
    elements += 1
    for prop, cv in c.items():
        if prop in ('i', 'el') or prop not in o:
            continue
        ov = o[prop]
        if not comparable(prop, ov, cv):
            continue
        checked += 1
        if norm(prop, ov) != norm(prop, cv):
            bad += 1
            badprops[prop] = badprops.get(prop, 0) + 1
            if verbose or bad <= 40:
                print('%4d %-30s %-22s ours %-28s chrome %s' % (o['i'], o['el'][:30], prop, ov, cv))
print('%d elements, %d values compared, %d differ' % (elements, checked, bad))
if badprops:
    print('  by property:', sorted(badprops.items(), key=lambda kv: -kv[1]))
sys.exit(1 if bad else 0)
