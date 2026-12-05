#!/usr/bin/env python3
"""Generate src/media/opus-silk-data.lisp from the SILK tables of libopus.

    scripts/gen-opus-silk-data.py LIBOPUS/silk src/media/opus-silk-data.lisp

LIBOPUS is the source of https://opus-codec.org (1.5.2).
"""
import re, sys, os

src = sys.argv[1]
out = sys.argv[2]

text = ""
for f in ["tables_other.c", "tables_gain.c", "tables_LTP.c", "tables_NLSF_CB_NB_MB.c",
          "tables_NLSF_CB_WB.c", "tables_pitch_lag.c", "tables_pulses_per_block.c",
          "pitch_est_tables.c", "table_LSF_cos.c", "resampler_rom.c"]:
    t = open(os.path.join(src, f)).read()
    t = re.sub(r"/\*.*?\*/", "", t, flags=re.S)
    t = re.sub(r"//[^\n]*", "", t)
    text += t + "\n"

macros = {"OFFSET_UVL_Q10": "100", "OFFSET_UVH_Q10": "240", "OFFSET_VL_Q10": "32",
          "OFFSET_VH_Q10": "100"}

def values(cname):
    m = re.search(r"\b" + cname + r"\s*(\[[^\]]*\]\s*)*=\s*\{", text)
    if not m:
        raise Exception("not found " + cname)
    i = m.end()
    depth = 1
    j = i
    while depth:
        if text[j] == "{": depth += 1
        elif text[j] == "}": depth -= 1
        j += 1
    body = text[i:j-1].replace("{", " ").replace("}", " ")
    for k, v in macros.items():
        body = body.replace(k, v)
    items = [x.strip() for x in body.split(",") if x.strip()]
    for x in items:
        assert re.fullmatch(r"[-+0-9 ()]+", x), (cname, x)
    return [int(eval(x)) for x in items]  # only digits, signs and parentheses

def lname(cname):
    n = cname
    if n.startswith("silk_"): n = n[5:]
    n = re.sub(r"([a-z0-9])([A-Z])", r"\1-\2", n)
    return "+" + n.lower().replace("_", "-") + "+"

tables = [
    # (C name, element type)
    ("silk_type_offset_VAD_iCDF", "u8"), ("silk_type_offset_no_VAD_iCDF", "u8"),
    ("silk_delta_gain_iCDF", "u8"), ("silk_gain_iCDF", "u8"),
    ("silk_uniform3_iCDF", "u8"), ("silk_uniform4_iCDF", "u8"), ("silk_uniform5_iCDF", "u8"),
    ("silk_uniform6_iCDF", "u8"), ("silk_uniform8_iCDF", "u8"),
    ("silk_NLSF_EXT_iCDF", "u8"), ("silk_NLSF_interpolation_factor_iCDF", "u8"),
    ("silk_pitch_delta_iCDF", "u8"), ("silk_pitch_lag_iCDF", "u8"),
    ("silk_pitch_contour_iCDF", "u8"), ("silk_pitch_contour_NB_iCDF", "u8"),
    ("silk_pitch_contour_10_ms_iCDF", "u8"), ("silk_pitch_contour_10_ms_NB_iCDF", "u8"),
    ("silk_LTP_per_index_iCDF", "u8"), ("silk_LTP_gain_iCDF_0", "u8"),
    ("silk_LTP_gain_iCDF_1", "u8"), ("silk_LTP_gain_iCDF_2", "u8"),
    ("silk_LTPscale_iCDF", "u8"), ("silk_LTP_gain_vq_0", "s8"), ("silk_LTP_gain_vq_1", "s8"),
    ("silk_LTP_gain_vq_2", "s8"), ("silk_LTPScales_table_Q14", "s16"),
    ("silk_rate_levels_iCDF", "u8"), ("silk_pulses_per_block_iCDF", "u8"),
    ("silk_shell_code_table0", "u8"), ("silk_shell_code_table1", "u8"),
    ("silk_shell_code_table2", "u8"), ("silk_shell_code_table3", "u8"),
    ("silk_shell_code_table_offsets", "u8"), ("silk_sign_iCDF", "u8"), ("silk_lsb_iCDF", "u8"),
    ("silk_LBRR_flags_2_iCDF", "u8"), ("silk_LBRR_flags_3_iCDF", "u8"),
    ("silk_stereo_pred_joint_iCDF", "u8"), ("silk_stereo_pred_quant_Q13", "s16"),
    ("silk_stereo_only_code_mid_iCDF", "u8"), ("silk_Quantization_Offsets_Q10", "s16"),
    ("silk_CB_lags_stage2", "s8"), ("silk_CB_lags_stage2_10_ms", "s8"),
    ("silk_CB_lags_stage3", "s8"), ("silk_CB_lags_stage3_10_ms", "s8"),
    ("silk_LSFCosTab_FIX_Q12", "s16"), ("silk_resampler_frac_FIR_12", "s16"),
    ("silk_NLSF_CB1_NB_MB_Q8", "u8"), ("silk_NLSF_CB1_Wght_Q9", "s16"),
    ("silk_NLSF_CB1_iCDF_NB_MB", "u8"), ("silk_NLSF_PRED_NB_MB_Q8", "u8"),
    ("silk_NLSF_CB2_SELECT_NB_MB", "u8"), ("silk_NLSF_CB2_iCDF_NB_MB", "u8"),
    ("silk_NLSF_DELTA_MIN_NB_MB_Q15", "s16"),
    ("silk_NLSF_CB1_WB_Q8", "u8"), ("silk_NLSF_CB1_WB_Wght_Q9", "s16"),
    ("silk_NLSF_CB1_iCDF_WB", "u8"), ("silk_NLSF_PRED_WB_Q8", "u8"),
    ("silk_NLSF_CB2_SELECT_WB", "u8"), ("silk_NLSF_CB2_iCDF_WB", "u8"),
    ("silk_NLSF_DELTA_MIN_WB_Q15", "s16"),
]
types = {"u8": "(unsigned-byte 8)", "s8": "(signed-byte 8)", "s16": "(signed-byte 16)"}
ranges = {"u8": (0, 255), "s8": (-128, 127), "s16": (-32768, 32767)}

o = []
o.append(""";;;; The tables of the SILK decoder of Opus (RFC 6716, section 4.2), from
;;;; the silk/tables_*.c, pitch_est_tables.c, table_LSF_cos.c and
;;;; resampler_rom.c of libopus 1.5.2, made by scripts/gen-opus-silk-data.py.
;;;; Multi-dimensional C arrays are flattened in row order.  Do not edit by
;;;; hand.
""")
o.append("(defpackage :clairn/media/opus-silk-data\n  (:use :cl)\n  (:export")
for c, t in tables:
    o.append("   #:" + lname(c))
o[-1] += "))"
o.append("(in-package :clairn/media/opus-silk-data)\n")
o.append("""(defmacro define-table (name type values)
  `(defparameter ,name
     (make-array ,(length values) :element-type ',type :initial-contents ',values)))
""")
for c, t in tables:
    v = values(c)
    lo, hi = ranges[t]
    assert all(lo <= x <= hi for x in v), c
    lines = []
    for i in range(0, len(v), 16):
        lines.append(" ".join(str(x) for x in v[i:i+16]))
    o.append("(define-table %s %s\n  (%s))\n" % (lname(c), types[t], "\n   ".join(lines)))
open(out, "w").write("\n".join(o))
print("ok", len(tables))
