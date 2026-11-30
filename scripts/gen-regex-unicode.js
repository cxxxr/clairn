#!/usr/bin/env node
// Generate src/regex/unicode-data.lisp: the Unicode property tables and the
// case mappings that the regular-expression engine needs.
//
//     node scripts/gen-regex-unicode.js UCD-DIR
//
// UCD-DIR holds PropertyAliases.txt, PropertyValueAliases.txt and
// CaseFolding.txt of the Unicode version of this Node.js
// (https://www.unicode.org/Public/<version>/ucd/), and emoji-sequences.txt
// and emoji-zwj-sequences.txt (https://www.unicode.org/Public/<version>/emoji/).  The names come from those
// files; the sets themselves are asked of V8 (/\p{...}/u), so that the tables
// agree with the engine the tests compare against.
'use strict';
const fs = require('fs');
const path = require('path');
const ucd = process.argv[2];
if (!ucd) { console.error('usage: gen-regex-unicode.js UCD-DIR'); process.exit(1); }

function lines(name) {
  return fs.readFileSync(path.join(ucd, name), 'utf8').split('\n')
    .map(l => l.replace(/#.*/, '').trim()).filter(l => l);
}

// ---- every code point but the surrogates, in one string
const parts = [];
{
  let s = '';
  for (let c = 0; c < 0xD800; c++) s += String.fromCharCode(c);
  for (let c = 0xE000; c < 0x10000; c++) s += String.fromCharCode(c);
  parts.push(s);
  for (let p = 1; p <= 16; p++) {
    let t = '';
    for (let c = p * 0x10000; c < (p + 1) * 0x10000; c++) t += String.fromCodePoint(c);
    parts.push(t);
  }
}
const ALL = parts.join('');
function indexToCp(i) {
  if (i < 0xD800) return i;
  if (i < 0xF800) return i + 0x800;
  return 0x10000 + (i - 0xF800) / 2;
}
function rangesOf(expr) {
  let re;
  try { re = new RegExp('\\p{' + expr + '}+', 'gu'); } catch (e) { return null; }
  const ranges = [];
  for (const m of ALL.matchAll(re)) {
    const end = m.index + m[0].length;      // the last character is two units beyond the BMP
    const lo = indexToCp(m.index), hi = indexToCp(end > 0xF800 ? end - 2 : end - 1);
    // a run can cross the gap of the surrogates
    if (lo < 0xD800 && hi >= 0xE000) { ranges.push([lo, 0xD7FF], [0xE000, hi]); }
    else ranges.push([lo, hi]);
  }
  const one = new RegExp('^\\p{' + expr + '}$', 'u');
  let run = null;
  for (let c = 0xD800; c < 0xE000; c++) {
    if (one.test(String.fromCharCode(c))) {
      if (run && run[1] === c - 1) run[1] = c; else { run = [c, c]; ranges.push(run); }
    }
  }
  ranges.sort((a, b) => a[0] - b[0]);
  const merged = [];
  for (const r of ranges) {
    const last = merged[merged.length - 1];
    if (last && last[1] + 1 >= r[0]) last[1] = Math.max(last[1], r[1]); else merged.push([r[0], r[1]]);
  }
  return merged;
}

// ---- encoding: numbers as base-32 digits, low digit first; a digit below 32
// ends the number.  The alphabet has no character that a Lisp string escapes.
const ALPHABET = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz+/';
function num(n) {
  let s = '';
  for (;;) {
    const d = n % 32; n = Math.floor(n / 32);
    if (n === 0) { s += ALPHABET[d]; return s; }
    s += ALPHABET[d + 32];
  }
}
function encodeRanges(ranges) {
  let s = '', prev = 0;
  for (const [lo, hi] of ranges) { s += num(lo - prev) + num(hi - lo); prev = hi; }
  return s;
}
function encodePairs(pairs) {       // [[from, to]], sorted by from
  let s = '', prev = 0;
  for (const [from, to] of pairs) {
    const d = to - from;
    s += num(from - prev) + num(d >= 0 ? d * 2 : -d * 2 - 1);
    prev = from;
  }
  return s;
}

// ---- names
const binary = [];   // [names]
for (const l of lines('PropertyAliases.txt')) {
  const f = l.split(';').map(x => x.trim());
  binary.push([...new Set([f[1], f[0], ...f.slice(2)])]);
}
binary.push(['Any'], ['ASCII'], ['Assigned']);
const gc = [], sc = [];
for (const l of lines('PropertyValueAliases.txt')) {
  const f = l.split(';').map(x => x.trim());
  if (f[0] === 'gc') gc.push([...new Set([f[2], f[1], ...f.slice(3)])]);
  if (f[0] === 'sc') sc.push([...new Set([f[2], f[1], ...f.slice(3)])]);
}

const out = [];
const strings = new Map();   // data -> index
function intern(data) {
  if (!strings.has(data)) strings.set(data, strings.size);
  return strings.get(data);
}
const entries = [];
let total = 0;
function accepted(expr) { try { new RegExp('\\p{' + expr + '}', 'u'); return true; } catch (e) { return false; } }
for (const names of binary) {
  const ok = names.filter(n => accepted(n));
  if (!ok.length) continue;
  const r = rangesOf(ok[0]); total += r.length;
  entries.push(`(:binary ${JSON.stringify(ok).replace(/[\[\],]/g, ' ').trim().replace(/^/, '(').replace(/$/, ')')} ${intern(encodeRanges(r))})`);
}
function lispList(a) { return '(' + a.map(x => JSON.stringify(x)).join(' ') + ')'; }
for (const names of gc) {
  const ok = names.filter(n => accepted('gc=' + n));
  if (!ok.length) continue;
  const r = rangesOf('gc=' + ok[0]); total += r.length;
  entries.push(`(:gc ${lispList(ok)} ${intern(encodeRanges(r))})`);
}
for (const names of sc) {
  const ok = names.filter(n => accepted('sc=' + n));
  if (!ok.length) continue;
  const r = rangesOf('sc=' + ok[0]), x = rangesOf('scx=' + ok[0]); total += r.length + x.length;
  entries.push(`(:script ${lispList(ok)} ${intern(encodeRanges(r))} ${intern(encodeRanges(x))})`);
}

// ---- case mappings
// Canonicalize without u/v (ECMA-262 22.2.2.7.3): toUppercase, kept when it
// is one code unit and does not turn a non-ASCII character into ASCII.
const upper = [];
for (let c = 0; c < 0x10000; c++) {
  const s = String.fromCharCode(c), u = s.toUpperCase();
  if (u.length !== 1) continue;
  const cu = u.charCodeAt(0);
  if (c >= 128 && cu < 128) continue;
  if (cu !== c) upper.push([c, cu]);
}
// Simple case folding (statuses C and S of CaseFolding.txt).
const fold = [];
for (const l of lines('CaseFolding.txt')) {
  const f = l.split(';').map(x => x.trim());
  if (f[1] === 'C' || f[1] === 'S') fold.push([parseInt(f[0], 16), parseInt(f[2], 16)]);
}
fold.sort((a, b) => a[0] - b[0]);
// check both against V8
let bad = 0;
for (const [c, f] of fold) {
  if (!new RegExp('^\\u{' + f.toString(16) + '}$', 'iu').test(String.fromCodePoint(c))) bad++;
}
for (const [c, u] of upper) {
  if (!new RegExp('^\\u' + u.toString(16).padStart(4, '0') + '$', 'i').test(String.fromCharCode(c))) bad++;
}
if (bad) console.error('WARNING: ' + bad + ' case mappings disagree with V8');
bad = 0;

// ---- properties of strings (the v flag): emoji-sequences.txt and
// emoji-zwj-sequences.txt.  A sequence is its length, then each code point
// as the distance (zigzag) from the code point before in the stream.
const sequences = new Map();   // name -> [[code point ...]]
for (const file of ['emoji-sequences.txt', 'emoji-zwj-sequences.txt']) {
  for (const l of lines(file)) {
    const f = l.split(';').map(x => x.trim());
    const list = sequences.get(f[1]) || [];
    sequences.set(f[1], list);
    const range = /^([0-9A-F]+)\.\.([0-9A-F]+)$/.exec(f[0]);
    if (range) {
      for (let c = parseInt(range[1], 16); c <= parseInt(range[2], 16); c++) list.push([c]);
    } else {
      list.push(f[0].split(/\s+/).map(h => parseInt(h, 16)));
    }
  }
}
const stringEntries = [];
for (const [name, list] of sequences) {
  let ok;
  try { ok = new RegExp('^\\p{' + name + '}$', 'v'); } catch (e) { continue; }
  for (const seq of list) {
    if (!ok.test(String.fromCodePoint(...seq))) bad++;
  }
  let text = '', prev = 0;
  for (const seq of list) {
    text += num(seq.length);
    for (const c of seq) { const d = c - prev; text += num(d >= 0 ? d * 2 : -d * 2 - 1); prev = c; }
  }
  stringEntries.push(`(${JSON.stringify(name)} . "${text}")`);
}
if (bad) console.error('WARNING: ' + bad + ' sequences disagree with V8');

const data = [...strings.keys()];
out.push(`;;;; Unicode ${process.versions.unicode} data for the regular-expression engine.
;;;; GENERATED by scripts/gen-regex-unicode.js; do not edit.
;;;;
;;;; A set is a string of numbers (decoded by DECODE-NUMBERS in unicode.lisp):
;;;; for each range, the gap from the end of the range before and its length
;;;; minus one.  A case mapping is, for each character, the gap from the
;;;; character before and the distance to its image (zigzag).

(defpackage :clairn/regex/unicode-data
  (:use :cl)
  (:export #:*unicode-sets* #:*unicode-properties* #:*unicode-string-properties*
           #:*case-upper-data* #:*case-fold-data*))
(in-package :clairn/regex/unicode-data)

(defparameter *unicode-sets*
  (vector
${data.map(d => ' "' + d + '"').join('\n')}))

;;; (:binary names set) (:gc names set) (:script names script-set extensions-set)
(defparameter *unicode-properties*
  '(${entries.join('\n    ')}))

;;; Properties of strings; RGI_Emoji is all of them together.
(defparameter *unicode-string-properties*
  '(${stringEntries.join('\n    ')}))

(defparameter *case-upper-data*
  "${encodePairs(upper)}")

(defparameter *case-fold-data*
  "${encodePairs(fold)}")
`);
const target = path.join(__dirname, '..', 'src', 'regex', 'unicode-data.lisp');
fs.writeFileSync(target, out.join('\n'));
console.error(`${entries.length} properties, ${data.length} sets, ${total} ranges, ` +
              `${upper.length} uppercase and ${fold.length} folding pairs -> ${target}`);
