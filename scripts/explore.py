#!/usr/bin/env python3
"""Find what goes wrong when a user works a page: scroll, follow the links
inside the page, follow a link and go back.  The same input events are given
to Clairn and to Chrome, and after each step the two are compared:

  url        the URL differs (a link that is not followed, or followed wrong)
  title      document.title differs (when it was the same before the step)
  focus      the focused element differs (Tab, a click on a control, a dialog)
  control    the value of a control, or a details or dialog being open, differs
  scroll     a scroll of the wheel moved the page by another amount
  view       after a click, back or forward, the page shows another part of
             the document (a link inside the page that does not jump)
  moved      a box moved in the document unlike in Chrome (position: sticky
             or fixed that does not stick, a box that scripts move)
  flicker    Clairn only: after the input, without another input, a box of
             the window moved (it is drawn in one place, then in another);
             after a step that loads another document, only a box that
             moves and comes back (the page is drawn while it is built)

Layout that differs from Chrome from the start does not count: the boxes
are compared by how they move from the first step on.

  scripts/explore.py URL [--out DIR] [--clysm] [--steps FILE] [--width W --height H]

Writes DIR/report.md (the findings, with the commands that reproduce
them), DIR/report.json and the screenshots of both browsers after each
step (DIR/chrome-NN.png, DIR/clairn-NN.png).  --steps FILE: the actions,
one a line (scroll DY | click-on SELECTOR | back | forward | key NAME |
wait MS | type TEXT | hover-on SELECTOR | dblclick-on SELECTOR |
focus-on SELECTOR | select-option SELECTOR VALUE | reload | goto URL |
resize W H | click X Y | mouse-down X Y [left|middle|right] [ctrl] [shift]
[alt] [meta] [count=N] | mouse-up X Y [BUTTON] [MODIFIERS] |
mouse-move X Y [MODIFIERS] | drag X1 Y1 X2 Y2; X Y in Clairn's window, the
page below its 36 px toolbar), in place of those made from the page.  Exit status 1 when
something was found."""

import argparse
import json
import os
import statistics
import subprocess
import sys
import tempfile
import urllib.parse
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
TOOLBAR = 36          # the height of Clairn's toolbar: Chrome's viewport is this much lower
MOVE = 24             # px: less than this is not a difference

# The state after a step, the same script in both browsers: the URL, the
# scrolling and the border box (relative to the viewport) of each element.
STATE_JS = r"""(() => {
  const out = [];
  for (const e of document.querySelectorAll('*')) {
    if (e.checkVisibility && !e.checkVisibility()) continue;
    const r = e.getBoundingClientRect();
    if (!(r.width > 0 && r.height > 0)) continue;
    const id = e.id ? '#' + e.id : '';
    const cls = [...e.classList].slice(0, 2).map((c) => '.' + c).join('');
    out.push([e.localName + id + cls, Math.round(r.left), Math.round(r.top),
              Math.round(r.width), Math.round(r.height)]);
  }
  const a = document.activeElement;
  const active = a && a !== document.body && a !== document.documentElement
    ? a.localName + (a.id ? '#' + a.id : '') + [...a.classList].slice(0, 2).map((c) => '.' + c).join('') : '';
  // the values of the controls (that the user changes) and what is open
  const controls = [...document.querySelectorAll('input, select, textarea, details, dialog')].slice(0, 200).map((e) =>
    e.localName === 'details' || e.localName === 'dialog' ? (e.open ? 'open' : '')
    : e.type === 'checkbox' || e.type === 'radio' ? (e.checked ? 'on' : '') : String(e.value).slice(0, 40));
  return 'state ' + JSON.stringify({url: location.href, scrollY: Math.round(scrollY),
    scrollHeight: Math.round(document.documentElement.scrollHeight),
    innerHeight: innerHeight, title: document.title, active, controls, els: out});
})()"""

# What to try on the page: links inside the page (whose target exists) and
# a link to another page of the same site.
CANDIDATES_JS = r"""(() => {
  const shown = (e) => { const r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; };
  const fragments = [], seen = new Set();
  for (const a of document.querySelectorAll('a[href^="#"]')) {
    const href = a.getAttribute('href');
    if (href.length < 2 || seen.has(href) || !shown(a)) continue;
    let name; try { name = decodeURIComponent(href.slice(1)); } catch { continue; }
    if (!document.getElementById(name) && !document.getElementsByName(name).length) continue;
    seen.add(href); fragments.push(href);
  }
  let link = null;
  for (const a of document.querySelectorAll('main a[href], article a[href], #content a[href], a[href]')) {
    const href = a.getAttribute('href');
    if (!shown(a) || href.startsWith('#') || a.target === '_blank') continue;
    let u; try { u = new URL(a.href); } catch { continue; }
    if (u.origin !== location.origin || u.pathname === location.pathname) continue;
    if ((a.textContent || '').trim().length < 2) continue;
    link = href; break;
  }
  return JSON.stringify({fragments, link});
})()"""


def css_string(s):
    return '"' + s.replace('\\', '\\\\').replace('"', '\\"') + '"'


def link_selector(href):
    return 'a[href=' + css_string(href) + ']'


def make_actions(url, width, height):
    """Actions for URL, from what Chrome finds on the page."""
    out = subprocess.run(['node', os.path.join(HERE, 'chrome-ref.mjs'), 'eval', url, CANDIDATES_JS,
                          str(width), str(height - TOOLBAR)],
                         capture_output=True, text=True, timeout=180)
    try:
        found = json.loads(out.stdout.strip().splitlines()[-1])
    except (IndexError, ValueError):
        sys.stderr.write('explore: could not look at the page in Chrome\n' + out.stderr[-2000:])
        found = {'fragments': [], 'link': None}
    actions = ['scroll 400', 'scroll 400', 'scroll 400', 'scroll -800']
    fragments = found['fragments']
    if len(fragments) > 4:
        # spread over the page: the first, the last and two between
        n = len(fragments)
        fragments = [fragments[i] for i in sorted({0, n // 3, 2 * n // 3, n - 1})]
    actions += ['click-on ' + link_selector(h) for h in fragments]
    if fragments:
        actions += ['back']
    if found['link']:
        actions += ['click-on ' + link_selector(found['link']), 'back']
    return actions


def run_chrome(url, actions, out_dir, width, height):
    steps = ['eval ' + STATE_JS, 'screenshot ' + os.path.join(out_dir, 'chrome-00.png')]
    for k, action in enumerate(actions, 1):
        steps += [action, 'eval ' + STATE_JS,
                  'screenshot ' + os.path.join(out_dir, 'chrome-%02d.png' % k)]
    with tempfile.NamedTemporaryFile('w', suffix='.json', delete=False) as f:
        json.dump(steps, f)
    try:
        out = subprocess.run(['node', os.path.join(HERE, 'chrome-ref.mjs'), 'scenario', url, f.name,
                              str(width), str(height - TOOLBAR)],
                             capture_output=True, text=True, timeout=900)
    finally:
        os.unlink(f.name)
    return parse_output(out.stdout, {})


def run_clairn(url, actions, out_dir, impl):
    commands = ['record-frames on', 'eval ' + STATE_JS,
                'screenshot ' + os.path.join(out_dir, 'clairn-00.png')]
    step_of = {}   # the number of a command (as Clairn counts them, from 1) -> its action
    for k, action in enumerate(actions, 1):
        commands.append(action)
        step_of[len(commands)] = k
        commands += ['eval ' + STATE_JS, 'screenshot ' + os.path.join(out_dir, 'clairn-%02d.png' % k)]
    out = subprocess.run([os.path.join(HERE, 'clairn-' + impl), 'open', url] + commands,
                         capture_output=True, text=True, timeout=1800)
    return parse_output(out.stdout, step_of)


def parse_output(text, step_of):
    """The states (in order), the frames of each action and the other lines."""
    states, frames, notes = [], {}, []
    for line in text.splitlines():
        if line.startswith('state '):
            states.append(json.loads(line[6:]))
        elif line.startswith('frame '):
            _, step, number, scroll, boxes = line.split(' ', 4)
            k = step_of.get(int(step))
            if k is not None:
                frames.setdefault(k, []).append((int(scroll), json.loads(boxes)))
        elif line.startswith(('no element', 'unknown command', 'error')):
            notes.append(line)
    return {'states': states, 'frames': frames, 'notes': notes}


def keyed(state):
    """key -> (x, y, w, h); the key is the label and the how-manieth element of that label."""
    out, count = {}, {}
    for label, x, y, w, h in state['els']:
        n = count.get(label, 0)
        count[label] = n + 1
        out['%s@%d' % (label, n)] = (x, y, w, h)
    return out


def frame_keyed(boxes):
    """index -> box of a frame of Clairn ([index, label, x, y, w, h]): the
    same element has the same index in all the pictures of a step."""
    return {b[0]: b for b in boxes}


def document_url(url):
    return urllib.parse.unquote(url.split('#')[0])


def same_url(a, b):
    a, b = urllib.parse.unquote(a), urllib.parse.unquote(b)
    return a.rstrip('#') == b.rstrip('#')


def visible(box, height):
    return box[1] < height and box[1] + box[3] > 0


def outermost(items, key_of_box):
    """Of the ITEMS (sorted largest first), those not inside an earlier one."""
    chosen = []
    for item in items:
        x, y, w, h = key_of_box(item)
        if any(cx <= x and cy <= y and x + w <= cx + cw and y + h <= cy + ch
               for cx, cy, cw, ch in (key_of_box(c) for c in chosen)):
            continue
        chosen.append(item)
    return chosen


def compare(actions, chrome, clairn):
    findings = []
    cs, rs = chrome['states'], clairn['states']
    n = min(len(cs), len(rs))
    if n < len(actions) + 1:
        findings.append({'step': n, 'kind': 'incomplete',
                         'detail': 'states: Chrome %d, Clairn %d of %d' % (len(cs), len(rs), len(actions) + 1)})
    c0, r0 = (keyed(cs[0]), keyed(rs[0])) if n else ({}, {})
    for k in range(1, n):
        action = actions[k - 1]
        c, r, cp, rp = cs[k], rs[k], cs[k - 1], rs[k - 1]
        ck, rk = keyed(c), keyed(r)
        height = c['innerHeight']

        def add(kind, detail, **extra):
            findings.append(dict(step=k, action=action, kind=kind, detail=detail, **extra))

        if not same_url(c['url'], r['url']):
            add('url', 'Chrome %s, Clairn %s' % (c['url'], r['url']))
            continue
        # (states from before these fields were added have none)
        if c.get('title') != r.get('title') and cp.get('title') == rp.get('title'):
            add('title', 'Chrome %r, Clairn %r' % (c.get('title'), r.get('title')))
        if c.get('active', '') != r.get('active', '') and \
                (cp.get('active', '') == rp.get('active', '') or c.get('active') != cp.get('active')):
            add('focus', 'the focused element: Chrome %r, Clairn %r' % (c.get('active'), r.get('active')))
        cc, rc = c.get('controls') or [], r.get('controls') or []
        if len(cc) == len(rc):
            changed = [i for i in range(len(cc)) if cc[i] != rc[i]
                       and (cp.get('controls') or [None] * len(cc))[i:i + 1] ==
                           (rp.get('controls') or [None] * len(rc))[i:i + 1]]
            if changed:
                add('control', 'the controls differ (the how-manieth input, select, textarea, details,'
                    ' dialog: Chrome, Clairn): %s' % ', '.join('%d: %r %r' % (i, cc[i], rc[i]) for i in changed[:6]))
        if action.startswith('scroll'):
            dc, dr = c['scrollY'] - cp['scrollY'], r['scrollY'] - rp['scrollY']
            c_end = c['scrollY'] in (0,) or c['scrollY'] >= c['scrollHeight'] - c['innerHeight'] - 2
            r_end = r['scrollY'] in (0,) or r['scrollY'] >= r['scrollHeight'] - r['innerHeight'] - 2
            if abs(dc - dr) > MOVE and not (c_end or r_end):
                add('scroll', 'the page scrolled by %d px in Chrome, %d px in Clairn' % (dc, dr))
        else:
            # the elements at the top of Chrome's view: where Clairn shows them
            near = sorted((key for key, box in ck.items()
                           if key in rk and 0 <= box[1] < height / 2 and box[3] < height / 3),
                          key=lambda key: ck[key][1])[:15]
            if near:
                offset = statistics.median(rk[key][1] - ck[key][1] for key in near)
                if abs(offset) > 40:
                    add('view', 'the view is %d px off: %s is at y %d in Chrome, %d in Clairn'
                        ' (scrollY %d / %d)' % (offset, near[0], ck[near[0]][1], rk[near[0]][1],
                                                c['scrollY'], r['scrollY']))
        # (when the view is off, the boxes that follow the scrolling are too: not counted)
        off = any(f['step'] == k and f['kind'] in ('scroll', 'view') for f in findings)
        if not off and document_url(c['url']) == document_url(cs[0]['url']):
            # how each box moved in the document since the first step
            moved = []
            for key, box in rk.items():
                if key in ck and key in c0 and key in r0 and (visible(box, height) or visible(ck[key], height)):
                    dc = (ck[key][1] + c['scrollY']) - (c0[key][1] + cs[0]['scrollY'])
                    dr = (box[1] + r['scrollY']) - (r0[key][1] + rs[0]['scrollY'])
                    # (and how it moved in the view: when the scrolling
                    # differs, a sticky or fixed box moves in the document
                    # by another amount, but stays at the same place in the view)
                    vc = ck[key][1] - c0[key][1]
                    vr = box[1] - r0[key][1]
                    if abs(dc - dr) > MOVE and abs(vc - vr) > MOVE:
                        moved.append((key, box, dc, dr))
            moved.sort(key=lambda m: -m[1][2] * m[1][3])
            for key, box, dc, dr in outermost(moved, lambda m: m[1])[:8]:
                add('moved', '%s moved %d px in the document in Chrome, %d px in Clairn'
                    ' (at y %d in Chrome\'s view, %d in Clairn\'s)' % (key, dc, dr, ck[key][1], box[1]),
                    element=key)
        # Clairn's pictures after the input: a box that moves without input
        frames = clairn['frames'].get(k, [])
        # (a step that loads another document: the page is built while the
        # pictures are taken, by its scripts and late resources, and boxes
        # are pushed down as what is above them arrives.  Chrome too paints
        # a page while it loads (it may also restore the page from its
        # back/forward cache and show it whole).  Only a box that moves
        # away and comes back flickers then.)
        loading = document_url(r['url']) != document_url(rp['url'])
        if len(frames) > 1:
            first_scroll, first = frames[0]
            # (the boxes are matched by the index that Clairn gives each
            # element in the pictures of a step: by label and place in
            # document order, an element inserted before one takes its name)
            start = frame_keyed(first)
            tracks = {}
            for scroll, boxes in frames[1:]:
                if scroll != first_scroll:
                    continue
                for key, b in frame_keyed(boxes).items():
                    if key in start:
                        tracks.setdefault(key, [start[key][3]]).append(b[3])
            jumps = {}
            for key, ys in tracks.items():
                away = [i for i, y in enumerate(ys) if abs(y - ys[0]) > MOVE]
                if not away:
                    continue
                if loading and not any(abs(y - ys[0]) <= MOVE for y in ys[away[0]:]):
                    continue
                jumps[key] = ys
            items = sorted(((key, start[key], ys) for key, ys in jumps.items()),
                           key=lambda j: -j[1][4] * j[1][5])
            said = set()
            for key, s, ys in outermost(items, lambda j: (j[1][2], j[1][3], j[1][4], j[1][5]))[:8]:
                shown = [ys[0]] + [y for i, y in enumerate(ys[1:], 1) if y != ys[i - 1]]
                text = '%s was drawn at y %s, then at y %s (%d pictures after the input%s)' \
                    % (s[1], shown[0], ', '.join(str(y) for y in shown[1:]), len(frames),
                       ', while the page loaded' if loading else '')
                if text not in said:
                    said.add(text)
                    add('flicker', text, element=s[1])
    return findings


def write_report(url, actions, findings, chrome, clairn, out_dir, impl):
    with open(os.path.join(out_dir, 'report.json'), 'w') as f:
        json.dump({'url': url, 'actions': actions, 'findings': findings,
                   'notes': {'chrome': chrome['notes'], 'clairn': clairn['notes']}},
                  f, ensure_ascii=False, indent=1)
    lines = ['# explore %s' % url, '',
             'Actions (step: action):', '']
    lines += ['%d. `%s`' % (k, a) for k, a in enumerate(actions, 1)]
    lines += ['', '%d findings.' % len(findings), '']
    for f in findings:
        k = f['step']
        lines.append('## step %d `%s`: %s' % (k, f.get('action', ''), f['kind']))
        lines.append('')
        lines.append(f['detail'])
        lines.append('')
        if f.get('action'):
            lines.append('- screenshots: `%s` `%s`' % (os.path.join(out_dir, 'chrome-%02d.png' % k),
                                                     os.path.join(out_dir, 'clairn-%02d.png' % k)))
            repro = ' '.join(shell_quote(a) for a in actions[:k])
            lines.append('- reproduce: `scripts/clairn-%s open %s %s "screenshot out.png"`'
                         % (impl, shell_quote(url), repro))
            lines.append('')
    for who, result in (('Chrome', chrome), ('Clairn', clairn)):
        if result['notes']:
            lines += ['', '%s said:' % who, ''] + ['    ' + n[:300] for n in result['notes'][:20]]
    with open(os.path.join(out_dir, 'report.md'), 'w') as f:
        f.write('\n'.join(lines) + '\n')


def shell_quote(s):
    return "'" + s.replace("'", "'\\''") + "'"


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('url')
    parser.add_argument('--out')
    parser.add_argument('--clysm', action='store_true')
    parser.add_argument('--steps')
    parser.add_argument('--width', type=int, default=1280)
    parser.add_argument('--height', type=int, default=800)
    args = parser.parse_args()
    url = args.url if '://' in args.url or args.url.startswith('data:') \
        else 'file://' + os.path.abspath(args.url)
    impl = 'clysm' if args.clysm else 'sbcl'
    out_dir = os.path.abspath(args.out or tempfile.mkdtemp(prefix='clairn-explore-'))
    os.makedirs(out_dir, exist_ok=True)
    if args.steps:
        with open(args.steps) as f:
            actions = [line.strip() for line in f if line.strip() and not line.startswith('#')]
    else:
        actions = make_actions(url, args.width, args.height)
    print('explore: %d actions: %s' % (len(actions), ' | '.join(actions)))
    with ThreadPoolExecutor(2) as pool:
        chrome_job = pool.submit(run_chrome, url, actions, out_dir, args.width, args.height)
        clairn_job = pool.submit(run_clairn, url, actions, out_dir, impl)
        chrome, clairn = chrome_job.result(), clairn_job.result()
    findings = compare(actions, chrome, clairn)
    write_report(url, actions, findings, chrome, clairn, out_dir, impl)
    for f in findings:
        print('step %d %-8s %s' % (f['step'], f['kind'], f['detail'][:200]))
    print('explore: %d findings; %s' % (len(findings), os.path.join(out_dir, 'report.md')))
    sys.exit(1 if findings else 0)


if __name__ == '__main__':
    main()
