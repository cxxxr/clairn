#!/usr/bin/env python3
"""Generate src/media/opus-celt-data.lisp from the CELT tables of libopus.

    scripts/gen-opus-celt-data.py LIBOPUS/celt src/media/opus-celt-data.lisp

LIBOPUS is the source of https://opus-codec.org (1.5.2).  The branches of
the fixed-point build and of custom modes are dropped first, as the decoder
follows the floating-point build.
"""
import re, sys
O = sys.argv[1].rstrip("/") + "/"
OUT = sys.argv[2]

FALSE = {"FIXED_POINT", "CUSTOM_MODES", "ENABLE_DEEP_PLC", "ENABLE_DRED", "ENABLE_OSCE", "ENABLE_QEXT",
         "OPUS_ARM_ASM", "OPUS_ARM_MAY_HAVE_NEON_INTR", "OPUS_HAVE_RTCD", "FUZZING", "ENABLE_HARDENING",
         "ENABLE_ASSERTIONS", "MIPSr1_ASM", "OPUS_ARM_PRESUME_NEON_INTR", "RESYNTH", "DISABLE_FLOAT_API",
         "OVERRIDE_vq_exp_rotation1", "FLOAT_APPROX", "ENABLE_RES24", "OPUS_X86_MAY_HAVE_SSE",
         "HAVE_ARM_NE10", "OPUS_CHECK_ASM", "MEASURE_NORM_MSE", "TEST_UNIT_DFT_C", "DUMP_MODES",
         "OPUS_FAST_INT64", "SMALL_FOOTPRINT", "DEBUG_ENCODE", "ENABLE_DEBUG"}
TRUE = {"FLOAT", "!FIXED_POINT"}

def float_build(src):
    """SRC without comments and without the branches of FALSE."""
    src = re.sub(r"/\*.*?\*/", "", src, flags=re.S)
    src = re.sub(r"//[^\n]*", "", src)
    out = []
    stack = []  # each: (active_parent, this_branch_state) state: True/False/None(unknown keep)

    def evalcond(c):
        c = c.strip()
        m = re.fullmatch(r"!?\s*defined\s*\(?\s*(\w+)\s*\)?", c)
        if m:
            neg = c.startswith("!")
            s = m.group(1)
            if s in FALSE: return neg
            return None
        if c in ("0",): return False
        if c in ("1",): return True
        names = re.findall(r"defined\s*\(?\s*(\w+)", c)
        if names and all(n in FALSE for n in names) and "!" not in c:
            return False
        return None

    def active():
        return all(s is not False for _, s in stack)

    for line in src.split("\n"):
        t = line.strip()
        m = re.match(r"#\s*(ifdef|ifndef|if|elif|else|endif)\b(.*)", t)
        if m:
            k, rest = m.group(1), m.group(2)
            if k == "ifdef":
                st = False if rest.strip() in FALSE else None
                stack.append([st is None, st])
            elif k == "ifndef":
                st = True if rest.strip() in FALSE else None
                stack.append([st is None, st])
            elif k == "if":
                st = evalcond(rest)
                stack.append([st is None, st])
            elif k == "elif":
                st = evalcond(rest)
                if stack[-1][1] is True: st = False
                stack[-1] = [stack[-1][0] or st is None, st]
            elif k == "else":
                st = stack[-1][1]
                stack[-1] = [stack[-1][0], None if st is None else (not st)]
            elif k == "endif":
                keep = stack.pop()[0]
                if keep and active(): out.append(line)
                continue
            if stack[-1][0] and active() and stack[-1][1] is None:
                out.append(line)
            continue
        if active() and t:
            out.append(line)

    return "\n".join(out)

def body(path, name):
    s = float_build(open(O + path).read())
    m = re.search(re.escape(name) + r"\s*(\[[^\]]*\])+\s*=\s*\{", s)
    i = m.end()
    depth = 1
    j = i
    while depth:
        if s[j] == "{": depth += 1
        elif s[j] == "}": depth -= 1
        j += 1
    return s[i:j - 1]

def ints(path, name):
    return [int(x, 0) for x in re.findall(r"-?(?:0x[0-9a-fA-F]+|\d+)U?", body(path, name).replace("U", ""))]

def floats(path, name):
    return [float(x) for x in re.findall(r"-?\d+\.\d*(?:e-?\d+)?", body(path, name))]

tables = [
    ("+ebands+", "(signed-byte 16)", ints("modes.c", "eband5ms"), None),
    ("+band-allocation+", "(unsigned-byte 8)", ints("modes.c", "band_allocation"), 231),
    ("+logn+", "(signed-byte 16)", ints("static_modes_float.h", "logN400"), 21),
    ("+cache-index+", "(signed-byte 16)", ints("static_modes_float.h", "cache_index50"), 105),
    ("+cache-bits+", "(unsigned-byte 8)", ints("static_modes_float.h", "cache_bits50"), 392),
    ("+cache-caps+", "(unsigned-byte 8)", ints("static_modes_float.h", "cache_caps50"), 168),
    ("+e-prob-model+", "(unsigned-byte 8)", ints("quant_bands.c", "e_prob_model"), 4 * 2 * 42),
    ("+pvq-u-data+", "(unsigned-byte 32)", ints("cwrs.c", "CELT_PVQ_U_DATA"), 1272),
    ("+window120+", "single-float", floats("static_modes_float.h", "window120"), 120),
    ("+e-means+", "single-float", floats("quant_bands.c", "eMeans"), 25),
]
docs = {
    "+ebands+": "The edges of the 21 bands of CELT, in units of 200 Hz at 2.5 ms (eband5ms).",
    "+band-allocation+": "The 11 allocation vectors of 21 bands, 1/32 bit per sample.",
    "+logn+": "log2 of the band widths, in 1/8 bit.",
    "+cache-index+": "Where each (LM, band) starts in +cache-bits+, or -1.",
    "+cache-bits+": "The bits that each number of pulses costs, per (LM, band).",
    "+cache-caps+": "The most bits a band can use, per (LM, channels, band).",
    "+e-prob-model+": "The Laplace parameters of coarse energy, [LM][intra][band*2].",
    "+pvq-u-data+": "U(N, K) of the PVQ codebook sizes, rows from +pvq-u-rows+.",
    "+window120+": "The MDCT window of the 120-sample overlap.",
    "+e-means+": "The mean band energies, in log2 units.",
}
out = [";;;; The tables of the CELT layer of Opus, taken from the reference decoder",
       ";;;; (libopus 1.5.2: modes.c, static_modes_float.h, quant_bands.c, cwrs.c) by",
       ";;;; scripts/gen-opus-celt-data.py.  Do not edit by hand.", "",
       "(defpackage :clairn/media/opus-celt-data", "  (:use :cl)",
       "  (:export " + " ".join("#:" + n for n, *_ in tables) + " #:+pvq-u-rows+))",
       "(in-package :clairn/media/opus-celt-data)", ""]
for name, ty, vals, n in tables:
    if n is not None:
        assert len(vals) == n, (name, len(vals), n)
    if ty == "single-float":
        items = ["%.9ef0" % v if v != 0 else "0.0f0" for v in vals]
        items = [x.replace("e", "f", 1).replace("f0", "") if "e" in x else x for x in items]
    else:
        items = [str(v) for v in vals]
    lines = []
    line = "    "
    for it in items:
        if len(line) + len(it) + 1 > 96:
            lines.append(line.rstrip())
            line = "    "
        line += it + " "
    lines.append(line.rstrip())
    out.append("(defparameter %s" % name)
    out.append("  (make-array %d :element-type '%s :initial-contents" % (len(vals), ty))
    out.append("   '(" + "\n".join(lines).strip() + "))")
    out.append('  "%s")' % docs[name])
    out.append("")
out.append("(defparameter +pvq-u-rows+ #(0 176 351 525 698 870 1041 1131 1178 1207 1226 1240 1248 1254 1257)")
out.append('  "The offsets of the rows of +pvq-u-data+.")')
open(OUT, "w").write("\n".join(out) + "\n")
