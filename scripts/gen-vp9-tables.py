#!/usr/bin/env python3
"""Generate src/media/vp9-tables.lisp from the sources of libvpx.

    scripts/gen-vp9-tables.py DIR > src/media/vp9-tables.lisp

DIR holds these files of https://github.com/webmproject/libvpx (side by
side, without their directories): vp9/common/vp9_entropymode.c,
vp9_seg_common.c, vp9_entropy.c, vp9_entropymv.c, vp9_quant_common.c,
vp9_filter.c, vp9_common_data.c, vp9_mvref_common.h, vp9_scan.c, and
vpx_dsp/prob.h.
"""
import re, sys
REF = sys.argv[1]

ENUM = {}
for i, n in enumerate('4X4 4X8 8X4 8X8 8X16 16X8 16X16 16X32 32X16 32X32 32X64 64X32 64X64'.split()):
    ENUM['BLOCK_' + n] = i
ENUM['BLOCK_INVALID'] = 13
for i, n in enumerate('4X4 8X8 16X16 32X32'.split()):
    ENUM['TX_' + n] = i
for i, n in enumerate('NONE HORZ VERT SPLIT'.split()):
    ENUM['PARTITION_' + n] = i
for i, n in enumerate('DC V H D45 D135 D117 D153 D207 D63 TM'.split()):
    ENUM[n + '_PRED'] = i
for i, n in enumerate('NEARESTMV NEARMV ZEROMV NEWMV'.split()):
    ENUM[n] = 10 + i
ENUM.update(EIGHTTAP=0, EIGHTTAP_SMOOTH=1, EIGHTTAP_SHARP=2, BILINEAR=3)
for i, n in enumerate('ZERO HNZVZ HZVNZ HNZVNZ'.split()):
    ENUM['MV_JOINT_' + n] = i
for i in range(11):
    ENUM['MV_CLASS_%d' % i] = i
for i, n in enumerate('ZERO ONE TWO THREE FOUR'.split()):
    ENUM[n + '_TOKEN'] = i
for i in range(1, 7):
    ENUM['CATEGORY%d_TOKEN' % i] = 4 + i
ENUM['EOB_TOKEN'] = 11
ENUM.update(BOTH_ZERO=0, ZERO_PLUS_PREDICTED=1, BOTH_PREDICTED=2, NEW_PLUS_NON_INTRA=3,
            BOTH_NEW=4, INTRA_PLUS_NON_INTRA=5, BOTH_INTRA=6, INVALID_CASE=9)

def strip(s):
    s = re.sub(r'//[^\n]*', '', s)
    return re.sub(r'/\*.*?\*/', '', s, flags=re.S)

FILES = {}
def text(f):
    if f not in FILES:
        FILES[f] = strip(open(REF + '/' + f).read())
    return FILES[f]

def parse(f, name):
    s = text(f)
    m = re.search(r'\b' + name + r'\s*\[', s)
    if not m: raise Exception('no ' + name)
    i = s.index('= {', m.end()) + 2
    toks = re.findall(r'-?\s*INTER_OFFSET\(\w+\)|-?\s*\w+|[{},]', s[i:])
    pos = 0
    def node():
        nonlocal pos
        assert toks[pos] == '{'; pos += 1
        out = []
        while toks[pos] != '}':
            t = toks[pos]
            if t == '{':
                out.append(node())
            elif t == ',':
                pos += 1
            else:
                out.append(value(t)); pos += 1
        pos += 1
        return out
    return node()

def value(t):
    t = re.sub(r'\s', '', t)
    neg = t.startswith('-')
    if neg: t = t[1:]
    m = re.match(r'INTER_OFFSET\((\w+)\)', t)
    if m: v = ENUM[m.group(1)] - 10
    elif re.match(r'^\d+$', t): v = int(t)
    else: v = ENUM[t]
    return -v if neg else v

def flatten(x, dims):
    if not dims:
        out = []
        def walk(y):
            if isinstance(y, list):
                for z in y: walk(z)
            else: out.append(y)
        walk(x); return out
    if not isinstance(x, list): x = [x]
    out = []
    size = 1
    for d in dims[1:]: size *= d
    for k in range(dims[0]):
        if k < len(x):
            out.extend(flatten(x[k], dims[1:]) if len(dims) > 1 else flatten(x[k], []))
        else:
            out.extend([0] * size)
    if len(dims) == 1 and len(out) != dims[0]: raise Exception('size')
    return out

T = [
    # file, C name, Lisp name, dims (None: as written)
    ('vp9_entropymode.c', 'vp9_kf_y_mode_prob', 'kf-y-mode-probs', [10, 10, 9]),
    ('vp9_entropymode.c', 'vp9_kf_uv_mode_prob', 'kf-uv-mode-probs', [10, 9]),
    ('vp9_entropymode.c', 'default_if_y_probs', 'default-y-mode-probs', [4, 9]),
    ('vp9_entropymode.c', 'default_if_uv_probs', 'default-uv-mode-probs', [10, 9]),
    ('vp9_entropymode.c', 'vp9_kf_partition_probs', 'kf-partition-probs', [16, 3]),
    ('vp9_entropymode.c', 'default_partition_probs', 'default-partition-probs', [16, 3]),
    ('vp9_entropymode.c', 'default_inter_mode_probs', 'default-inter-mode-probs', [7, 3]),
    ('vp9_entropymode.c', 'vp9_intra_mode_tree', 'intra-mode-tree', [18]),
    ('vp9_entropymode.c', 'vp9_inter_mode_tree', 'inter-mode-tree', [6]),
    ('vp9_entropymode.c', 'vp9_partition_tree', 'partition-tree', [6]),
    ('vp9_entropymode.c', 'default_intra_inter_p', 'default-intra-inter-probs', [4]),
    ('vp9_entropymode.c', 'default_comp_inter_p', 'default-comp-inter-probs', [5]),
    ('vp9_entropymode.c', 'default_comp_ref_p', 'default-comp-ref-probs', [5]),
    ('vp9_entropymode.c', 'default_single_ref_p', 'default-single-ref-probs', [5, 2]),
    ('vp9_entropymode.c', 'default_skip_probs', 'default-skip-probs', [3]),
    ('vp9_entropymode.c', 'default_switchable_interp_prob', 'default-interp-filter-probs', [4, 2]),
    ('vp9_entropymode.c', 'vp9_switchable_interp_tree', 'interp-filter-tree', [4]),
    ('vp9_seg_common.c', 'vp9_segment_tree', 'segment-tree', [14]),
    ('prob.h', 'count_to_update_factor', 'count-to-update-factor', [21]),
    ('vp9_entropy.c', 'vp9_coefband_trans_8x8plus', 'coefband-8x8plus', [1024]),
    ('vp9_entropy.c', 'vp9_coefband_trans_4x4', 'coefband-4x4', [16]),
    ('vp9_entropy.c', 'vp9_pareto8_full', 'pareto8-full', [255, 8]),
    ('vp9_entropy.c', 'default_coef_probs_4x4', 'default-coef-probs-4x4', [2, 2, 6, 6, 3]),
    ('vp9_entropy.c', 'default_coef_probs_8x8', 'default-coef-probs-8x8', [2, 2, 6, 6, 3]),
    ('vp9_entropy.c', 'default_coef_probs_16x16', 'default-coef-probs-16x16', [2, 2, 6, 6, 3]),
    ('vp9_entropy.c', 'default_coef_probs_32x32', 'default-coef-probs-32x32', [2, 2, 6, 6, 3]),
    ('vp9_entropymv.c', 'vp9_mv_joint_tree', 'mv-joint-tree', [6]),
    ('vp9_entropymv.c', 'vp9_mv_class_tree', 'mv-class-tree', [20]),
    ('vp9_entropymv.c', 'vp9_mv_fp_tree', 'mv-fp-tree', [6]),
    ('vp9_quant_common.c', 'dc_qlookup', 'dc-qlookup', [256]),
    ('vp9_quant_common.c', 'ac_qlookup', 'ac-qlookup', [256]),
    ('vp9_filter.c', 'sub_pel_filters_8', 'filters-regular', [16, 8]),
    ('vp9_filter.c', 'sub_pel_filters_8lp', 'filters-smooth', [16, 8]),
    ('vp9_filter.c', 'sub_pel_filters_8s', 'filters-sharp', [16, 8]),
    ('vp9_filter.c', 'bilinear_filters', 'filters-bilinear', [16, 8]),
    ('vp9_common_data.c', 'b_width_log2_lookup', 'b-width-log2', [13]),
    ('vp9_common_data.c', 'b_height_log2_lookup', 'b-height-log2', [13]),
    ('vp9_common_data.c', 'num_4x4_blocks_wide_lookup', 'num-4x4-wide', [13]),
    ('vp9_common_data.c', 'num_4x4_blocks_high_lookup', 'num-4x4-high', [13]),
    ('vp9_common_data.c', 'mi_width_log2_lookup', 'mi-width-log2', [13]),
    ('vp9_common_data.c', 'num_8x8_blocks_wide_lookup', 'num-8x8-wide', [13]),
    ('vp9_common_data.c', 'num_8x8_blocks_high_lookup', 'num-8x8-high', [13]),
    ('vp9_common_data.c', 'size_group_lookup', 'size-group', [13]),
    ('vp9_common_data.c', 'subsize_lookup', 'subsize-lookup', [4, 13]),
    ('vp9_common_data.c', 'max_txsize_lookup', 'max-txsize-lookup', [13]),
    ('vp9_common_data.c', 'tx_mode_to_biggest_tx_size', 'tx-mode-to-biggest-tx-size', [5]),
    ('vp9_common_data.c', 'ss_size_lookup', 'ss-size-lookup', [13, 2, 2]),
    ('vp9_common_data.c', 'uv_txsize_lookup', 'uv-txsize-lookup', [13, 4, 2, 2]),
    ('vp9_common_data.c', 'partition_context_lookup', 'partition-context-lookup', [13, 2]),
    ('vp9_mvref_common.h', 'mode_2_counter', 'mode-2-counter', [14]),
    ('vp9_mvref_common.h', 'counter_to_context', 'counter-to-context', [19]),
    ('vp9_mvref_common.h', 'mv_ref_blocks', 'mv-ref-blocks', [13, 8, 2]),
]
for sz in ('4x4', '8x8', '16x16'):
    for kind in ('default', 'col', 'row'):
        n = {'4x4': 16, '8x8': 64, '16x16': 256}[sz]
        T.append(('vp9_scan.c', '%s_scan_%s' % (kind, sz), '%s-scan-%s' % (kind, sz), [n]))
        T.append(('vp9_scan.c', '%s_scan_%s_neighbors' % (kind, sz),
                  '%s-scan-%s-neighbors' % (kind, sz), [2 * (n + 1)]))
T.append(('vp9_scan.c', 'default_scan_32x32', 'default-scan-32x32', [1024]))
T.append(('vp9_scan.c', 'default_scan_32x32_neighbors', 'default-scan-32x32-neighbors', [2050]))

out = [';;;; The tables of VP9, taken from libvpx (BSD license, Copyright (c) 2010',
       ';;;; The WebM project authors) by scripts/gen-vp9-tables.py.  Do not edit by',
       ';;;; hand.',
       '',
       '(defpackage :clairn/media/vp9-tables',
       '  (:use :cl)',
       '  (:export']
names = ['*%s*' % t[2] for t in T]
out.append('\n'.join('   #:' + n for n in names) + '))')
out.append('(in-package :clairn/media/vp9-tables)')
out.append('''
(defmacro define-table (name count &rest values)
  "Defines NAME as a vector of the COUNT VALUES, of the smallest type that holds them."
  (unless (= (length values) count)
    (error "~A: ~D values, expected ~D" name (length values) count))
  (let ((type (cond ((every (lambda (v) (<= 0 v 255)) values) '(unsigned-byte 8))
                    ((every (lambda (v) (<= -32768 v 32767)) values) '(signed-byte 16))
                    (t 'fixnum))))
    `(defparameter ,name
       (make-array ,count :element-type ',type :initial-contents ',values))))
''')
for f, c, l, dims in T:
    vals = flatten(parse(f, c), dims)
    n = 1
    for d in dims: n *= d
    if len(vals) != n: raise Exception('%s: %d != %d' % (c, len(vals), n))
    lines = []
    for k in range(0, len(vals), 20):
        lines.append('  ' + ' '.join(str(v) for v in vals[k:k+20]))
    out.append(';; %s %s\n(define-table *%s* %d\n%s)\n' % (c, dims, l, n, '\n'.join(lines)))
print('\n'.join(out))
