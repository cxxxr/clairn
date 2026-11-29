#!/usr/bin/env python3
"""Copy a page and what it needs (style sheets, images, fonts) from the Web
Archive into a directory, for comparing with Chrome when the site itself
cannot be reached:

  scripts/mirror-page.py URL DIRECTORY [TIMESTAMP]
  scripts/layout-diff DIRECTORY/index.html

TIMESTAMP: the version to take (yyyymmddhhmmss or a prefix; default 2026)."""
import re, subprocess, sys, time, os, hashlib, urllib.parse
if len(sys.argv) < 3:
    sys.exit(__doc__)
page = sys.argv[1]
out = sys.argv[2]
os.makedirs(out, exist_ok=True)
base_archive = "https://web.archive.org/web/%sid_/" % (sys.argv[3] if len(sys.argv) > 3 else "2026")
def fetch(url, binary=True):
    for attempt in range(4):
        r = subprocess.run(["curl", "-s", "-L", "--compressed", "--max-time", "40", base_archive + url], capture_output=True)
        if r.returncode == 0 and len(r.stdout) > 0 and b"<title>429" not in r.stdout[:300]:
            return r.stdout
        time.sleep(3 + 3 * attempt)
    return None
def local(url):
    ext = os.path.splitext(urllib.parse.urlparse(url).path)[1] or ".bin"
    return hashlib.md5(url.encode()).hexdigest()[:10] + ext
html = fetch(page).decode("utf-8", "replace")
urls = set()
for m in re.finditer(r'''(?:href|src)=["']([^"'#]+)["']''', html):
    u = m.group(1)
    if re.search(r'\.(css|png|jpg|jpeg|gif|svg|ico|webp)(\?|$)', u):
        urls.add(u)
done = {}
def get(u, referer):
    absu = urllib.parse.urljoin(referer, u)
    if absu in done: return done[absu]
    time.sleep(1.5)
    data = fetch(absu)
    name = local(absu)
    done[absu] = name if data else None
    if data:
        if name.endswith(".css"):
            text = data.decode("utf-8", "replace")
            def sub(m):
                inner = m.group(1).strip('"\' ')
                if inner.startswith("data:"): return m.group(0)
                n = get(inner, absu)
                return "url(%s)" % (n or inner)
            text = re.sub(r'url\(([^)]+)\)', sub, text)
            def imp(m):
                n = get(m.group(1), absu)
                return '@import "%s"' % (n or m.group(1))
            text = re.sub(r'@import\s+["\']([^"\']+)["\']', imp, text)
            data = text.encode("utf-8")
        open(os.path.join(out, name), "wb").write(data)
    print(absu, "->", done[absu], file=sys.stderr)
    return done[absu]
for u in sorted(urls):
    n = get(u, page)
    if n: html = html.replace('"%s"' % u, '"%s"' % n).replace("'%s'" % u, "'%s'" % n)
open(os.path.join(out, "index.html"), "w").write(html)
