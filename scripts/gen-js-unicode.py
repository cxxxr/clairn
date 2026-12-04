#!/usr/bin/env python3
"""Generate src/js/unicode-data.lisp: the Unicode data of the JavaScript
engine (case conversion and normalization), from python3's unicodedata.

    scripts/gen-js-unicode.py [--check UCD-DIR] > src/js/unicode-data.lisp

Everything comes from unicodedata and str.upper()/str.lower() (which apply
the unconditional mappings of SpecialCasing.txt), except Soft_Dotted and the
Word_Break values that make a character Case_Ignorable, which are embedded
below.  With --check, what is derived is compared with the files of the
Unicode Character Database in UCD-DIR (SpecialCasing.txt,
DerivedCoreProperties.txt, DerivedNormalizationProps.txt, PropList.txt).

The tables are strings of numbers (decoded on first use by DECODE-UNICODE-NUMBERS in
unicode.lisp): a number is written in base 32, most significant digit first,
the digits before the last as the characters ( to G and the last as ] to |.
"""
import os, sys, unicodedata

UD = unicodedata
MAX = 0x110000
TABLE_END = 0x30000        # the properties table of unicode.lisp ends here

# ---- embedded data (PropList.txt and WordBreakProperty.txt, Unicode 16.0)

SOFT_DOTTED = """0069-006A 012F 0249 0268 029D 02B2 03F3 0456 0458 1D62 1D96
1DA4 1DA8 1E2D 1ECB 2071 2148-2149 2C7C 1D422-1D423 1D456-1D457 1D48A-1D48B
1D4BE-1D4BF 1D4F2-1D4F3 1D526-1D527 1D55A-1D55B 1D58E-1D58F 1D5C2-1D5C3
1D5F6-1D5F7 1D62A-1D62B 1D65E-1D65F 1D692-1D693 1DF1A 1E04C-1E04D 1E068"""

# Word_Break = MidLetter, MidNumLet or Single_Quote
WORD_BREAK_MID = """0027 002E 003A 00B7 0387 055F 05F4 2018 2019 2024 2027
FE13 FE52 FE55 FF07 FF0E FF1A"""


def parse_set(text):
    s = set()
    for item in text.split():
        if "-" in item:
            a, b = item.split("-")
            s.update(range(int(a, 16), int(b, 16) + 1))
        else:
            s.add(int(item, 16))
    return s


soft_dotted = parse_set(SOFT_DOTTED)
word_break_mid = parse_set(WORD_BREAK_MID)


def is_surrogate(c):
    return 0xD800 <= c <= 0xDFFF


def is_hangul_syllable(c):
    return 0xAC00 <= c <= 0xD7A3


codes = [c for c in range(MAX) if not is_surrogate(c)]

# ---- case

upper, lower = {}, {}          # code -> list of code points (when it changes)
for c in codes:
    s = chr(c)
    u, l = s.upper(), s.lower()
    if u != s:
        upper[c] = [ord(x) for x in u]
    if l != s:
        lower[c] = [ord(x) for x in l]

# the lowercase of U+0130 and the final sigma are handled by code
assert [c for c in lower if len(lower[c]) > 1] == [0x130]
assert lower[0x130] == [0x69, 0x307] and lower[0x3A3] == [0x3C3]
del lower[0x130]
upper_special = {c: m for c, m in upper.items() if len(m) > 1}
upper_simple = {c: m[0] for c, m in upper.items() if len(m) == 1}
lower_simple = {c: m[0] for c, m in lower.items()}
for table in (upper_simple, lower_simple):
    for c, m in table.items():
        assert (c < 0x10000) == (m < 0x10000)     # a plane is never left
        assert m > 1                              # 0 and 1 are marks in the tables
for c, m in upper_special.items():
    assert c < 0x10000 and all(x < 0x10000 for x in m)


def cased(c):
    s = chr(c)
    return s.islower() or s.isupper() or UD.category(s) == "Lt"


def case_ignorable(c):
    return UD.category(chr(c)) in ("Mn", "Me", "Cf", "Lm", "Sk") or c in word_break_mid


# ---- normalization

def nf(form, seq):
    return [ord(x) for x in UD.normalize(form, "".join(map(chr, seq)))]


canonical, compat = {}, {}     # full decompositions
pairs = {}                     # (first, second) -> primary composite
for c in codes:
    if is_hangul_syllable(c):
        continue
    d, kd = nf("NFD", [c]), nf("NFKD", [c])
    if d != [c]:
        canonical[c] = d
    if kd != d:
        compat[c] = kd
    one = UD.decomposition(chr(c))
    if one and not one.startswith("<"):
        parts = [int(x, 16) for x in one.split()]
        if len(parts) == 2 and nf("NFC", parts) == [c]:
            pairs[tuple(parts)] = c

seconds = {b for (_, b) in pairs}
seconds.update(range(0x1161, 0x1176))      # Hangul V
seconds.update(range(0x11A8, 0x11C3))      # Hangul T
# NFC_Quick_Check is Maybe for a character that may change when something
# comes before it: the second of a pair, and a composite whose decomposition
# starts with one (U+113C5 = U+113C2 U+113C2: after another U+113C2, the first
# two compose instead)
maybe = seconds | {c for c, d in canonical.items() if d[0] in seconds}

CCC_MASK = 0xFF
NFC_NO, NFKC_NO, CANONICAL, COMPAT = 0x100, 0x200, 0x400, 0x800
CASED, CASE_IGNORABLE, SOFT = 0x1000, 0x2000, 0x4000


def info(c):
    v = UD.combining(chr(c))
    if not is_hangul_syllable(c):
        if c in maybe or nf("NFC", [c]) != [c]:
            v |= NFC_NO
        if c in maybe or nf("NFKC", [c]) != [c]:
            v |= NFKC_NO
    if c in canonical:
        v |= CANONICAL
    if c in compat:
        v |= COMPAT
    if cased(c):
        v |= CASED
    if case_ignorable(c):
        v |= CASE_IGNORABLE
    if c in soft_dotted:
        v |= SOFT
    return v


infos = {c: info(c) for c in codes}
# beyond the table there are only the tags and variation selectors of plane
# 14 (Case_Ignorable), which unicode.lisp tests by range
beyond = {c for c in codes if c >= TABLE_END and infos[c]}
plane14 = {0xE0001} | set(range(0xE0020, 0xE0080)) | set(range(0xE0100, 0xE01F0))
assert beyond == plane14 and all(infos[c] == CASE_IGNORABLE for c in beyond)

# ---- optional comparison with the Unicode Character Database


def read_ucd(path):
    for line in open(path, encoding="utf-8"):
        line = line.split("#")[0].strip()
        if line:
            yield [f.strip() for f in line.split(";")]


def ucd_property(path, name, value_index=1):
    s = set()
    for f in read_ucd(path):
        if len(f) > value_index and f[value_index] == name:
            if ".." in f[0]:
                a, b = f[0].split("..")
                s.update(range(int(a, 16), int(b, 16) + 1))
            else:
                s.add(int(f[0], 16))
    return s


def check(ucd):
    core = os.path.join(ucd, "DerivedCoreProperties.txt")
    assert ucd_property(core, "Cased") == {c for c in codes if cased(c)}
    assert ucd_property(core, "Case_Ignorable") == {c for c in codes if case_ignorable(c)}
    assert ucd_property(os.path.join(ucd, "PropList.txt"), "Soft_Dotted") == soft_dotted
    norm = os.path.join(ucd, "DerivedNormalizationProps.txt")
    for prop, flag in (("NFC_QC", NFC_NO), ("NFKC_QC", NFKC_NO)):
        no = set()                # the values N and M: both are "not Yes"
        for f in read_ucd(norm):
            if len(f) > 2 and f[1] == prop:
                a, _, b = f[0].partition("..")
                no.update(range(int(a, 16), int(b or a, 16) + 1))
        mine = {c for c in codes if infos[c] & flag}
        assert no == mine, (prop, sorted(map(hex, no ^ mine))[:20])
    for prop, flag in (("NFD_QC", CANONICAL), ("NFKD_QC", CANONICAL | COMPAT)):
        no = set()
        for f in read_ucd(norm):
            if len(f) > 2 and f[1] == prop:
                a, _, b = f[0].partition("..")
                no.update(range(int(a, 16), int(b or a, 16) + 1))
        no -= set(range(0xAC00, 0xD7A4))
        assert no == {c for c in codes if infos[c] & flag}, prop
    excluded = ucd_property(norm, "Full_Composition_Exclusion")
    assert not (set(pairs.values()) & excluded)
    # the unconditional mappings of SpecialCasing.txt
    for f in read_ucd(os.path.join(ucd, "SpecialCasing.txt")):
        if len(f) > 4 and f[4]:
            continue                              # conditional
        c = int(f[0], 16)
        lo = [int(x, 16) for x in f[1].split()]
        up = [int(x, 16) for x in f[3].split()]
        assert upper.get(c, [c]) == up, hex(c)
        if c != 0x130:
            assert lower.get(c, [c]) == lo, hex(c)
    print("check: ok", file=sys.stderr)


if len(sys.argv) > 2 and sys.argv[1] == "--check":
    check(sys.argv[2])

# ---- output

HEAD, LAST = 40, 93


def number(n):
    assert n >= 0
    digits = [n & 31]
    n >>= 5
    while n:
        digits.append(n & 31)
        n >>= 5
    digits.reverse()
    return "".join(chr(HEAD + d) for d in digits[:-1]) + chr(LAST + digits[-1])


def zigzag(n):
    return n * 2 if n >= 0 else -n * 2 - 1


def emit(name, doc, numbers):
    text = "".join(number(n) for n in numbers)
    assert '"' not in text and "\\" not in text
    print()
    for line in doc.split("\n"):
        print(";;; " + line)
    print("(defparameter %s" % name)
    lines = [text[i:i + 100] for i in range(0, len(text), 100)] or [""]
    print(' "' + "\n".join(lines) + '")')
    return len(text)


def info_numbers():
    out, last_end, c = [], 0, 0
    while c < TABLE_END:
        v = infos.get(c, 0)
        if not v:
            c += 1
            continue
        e = c
        while e + 1 < TABLE_END and infos.get(e + 1, 0) == v:
            e += 1
        out += [c - last_end, e - c, v]
        last_end = e + 1
        c = e + 1
    return out


def mapping_numbers(table):
    out, last = [], 0
    for c in sorted(table):
        out += [c - last, zigzag(table[c] - c)]
        last = c
    return out


def sequence_numbers(table):
    out, last = [], 0
    for c in sorted(table):
        out += [c - last, len(table[c])] + table[c]
        last = c
    return out


def pair_numbers():
    out, last = [], 0
    for (a, b) in sorted(pairs):
        out += [a - last, b, pairs[(a, b)]]
        last = a
    return out


print(""";;;; Unicode %s data for the JavaScript engine: case conversion and
;;;; normalization.  GENERATED by scripts/gen-js-unicode.py; do not edit.
;;;;
;;;; Each table is a string of numbers (DECODE-UNICODE-NUMBERS in unicode.lisp reads
;;;; them, on first use): a number is in base 32, most significant digit
;;;; first, the digits before the last as the characters ( to G and the last
;;;; as ] to |.  Line breaks mean nothing.

(defpackage :clairn/js/unicode-data
  (:use :cl :clairn.util)
  (:export #:*unicode-canonical-data* #:*unicode-compat-data* #:*unicode-composition-data*
           #:*unicode-info-data* #:*unicode-lower-data* #:*unicode-upper-data*
           #:*unicode-upper-special-data*))
(in-package :clairn/js/unicode-data)""" % UD.unidata_version)

total = 0
total += emit("*unicode-info-data*",
              """The properties of the characters below U+30000, as runs: the gap from the
end of the run before, the length of the run minus one, the value.  A value
is the canonical combining class (bits 0-7) and the flags NFC_Quick_Check
is not Yes (8), NFKC_Quick_Check is not Yes (9), has a canonical
decomposition (10), has a compatibility decomposition that differs from the
canonical one (11), Cased (12), Case_Ignorable (13), Soft_Dotted (14).
Hangul syllables have no entry (their decomposition is computed).""",
              info_numbers())
total += emit("*unicode-upper-data*",
              """Uppercase mappings to one character: for each character, the gap from the
character before and the distance to its image (zigzag).""",
              mapping_numbers(upper_simple))
total += emit("*unicode-lower-data*",
              "Lowercase mappings, likewise (without U+0130, which code handles).",
              mapping_numbers(lower_simple))
total += emit("*unicode-upper-special-data*",
              """Uppercase mappings to several characters (SpecialCasing.txt, unconditional):
the gap from the character before, the length, the UTF-16 code units.""",
              sequence_numbers(upper_special))
total += emit("*unicode-canonical-data*",
              """Full canonical decompositions: the gap from the character before, the
length, the code points.""",
              sequence_numbers(canonical))
total += emit("*unicode-compat-data*",
              """Full compatibility decompositions of the characters for which they differ
from the canonical one, likewise.""",
              sequence_numbers(compat))
total += emit("*unicode-composition-data*",
              """Primary composites: the gap from the first character of the pair before,
the second character, the composite; in the order of (first, second).""",
              pair_numbers())
print("generated %d characters of tables" % total, file=sys.stderr)
