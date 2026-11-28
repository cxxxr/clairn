#!/usr/bin/env node
// Generate tests/data/regex-cases.json: what V8 answers for a corpus of
// regular expressions.  tests/regex/cases.lisp compares clairn.regex with it.
//
//     node scripts/gen-regex-tests.js [--test262 DIR] [--fuzz N] [--seed S] [--out FILE]
//
// The corpus is scripts/regex-corpus.js (written by hand), the property
// names of src/regex/unicode-data.lisp, and tests/data/regex-test262.json:
// the regular expressions that the tests of test262 execute.  With
// --test262 DIR (a checkout of https://github.com/tc39/test262) that file is
// made again, by running the tests with RegExp.prototype.exec recorded.
// Then come N (1500) random patterns of the seed S (1): more of them, with
// another seed and FILE outside the repository, to look for new differences.
//
// The file is {"inputs": [string ...], "cases": [case ...]}; a case is
// [pattern, flags, index of the input or null, lastIndex, expected].  EXPECTED is
// "error" (a SyntaxError), "ok" (INPUT is null: only compiled), null (no
// match) or the start and end of every group (-1, -1 when it took no part).
// The search begins at lastIndex; it is sticky when the flags have y.
'use strict';
const fs = require('fs');
const path = require('path');
const vm = require('vm');
const corpus = require('./regex-corpus.js');
const root = path.join(__dirname, '..');
const test262File = path.join(root, 'tests', 'data', 'regex-test262.json');

// ---- what V8 says

function compile(p, f, extra) {
  try { return new RegExp(p, f + extra); }
  catch (e) { if (e instanceof SyntaxError) return null; throw e; }
}
function expected(p, f, input, lastIndex) {
  if (!compile(p, f, '')) return 'error';
  if (input === null) return 'ok';
  const re = compile(p, f, (f.includes('d') ? '' : 'd') + (f.includes('g') || f.includes('y') ? '' : 'g'));
  re.lastIndex = lastIndex;
  const m = re.exec(input);
  if (!m) return null;
  const flat = [];
  for (const pair of m.indices) flat.push(pair ? pair[0] : -1, pair ? pair[1] : -1);
  return flat;
}

const seen = new Set();
const out = [];
function add(p, f, input, lastIndex, chain) {
  // the match at lastIndex and the CHAIN matches after it, as exec with g goes
  for (let i = 0; i <= chain; i++) {
    const key = JSON.stringify([p, f, input, lastIndex]);
    if (seen.has(key)) return;
    seen.add(key);
    const e = expected(p, f, input, lastIndex);
    out.push([p, f, e === 'error' ? null : input, e === 'error' ? 0 : lastIndex, e]);
    if (!Array.isArray(e) || f.includes('y') && e[1] === e[0] && e[1] >= input.length) return;
    lastIndex = e[1] === e[0] ? e[1] + 1 : e[1];
    if (lastIndex > input.length) return;
  }
}

// ---- test262

function frontmatter(source) {
  const m = /\/\*---([\s\S]*?)---\*\//.exec(source);
  const text = m ? m[1] : '';
  const list = name => {
    const a = new RegExp(name + ':\\s*\\[([^\\]]*)\\]').exec(text);
    if (a) return a[1].split(',').map(s => s.trim()).filter(Boolean);
    const b = new RegExp(name + ':\\s*\\n((?:\\s+-\\s*.*\\n?)+)').exec(text);
    return b ? b[1].split('\n').map(s => s.replace(/^\s*-\s*/, '').trim()).filter(Boolean) : [];
  };
  return { includes: list('includes'), flags: list('flags'), negative: /negative:/.test(text) };
}
function walk(dir, files) {
  if (!fs.existsSync(dir)) return files;
  for (const name of fs.readdirSync(dir).sort()) {
    const full = path.join(dir, name);
    if (fs.statSync(full).isDirectory()) walk(full, files);
    else if (name.endsWith('.js') && !name.includes('_FIXTURE')) files.push(full);
  }
  return files;
}
function extractTest262(dir) {
  const harness = name => fs.readFileSync(path.join(dir, 'harness', name), 'utf8');
  const dirs = ['test/built-ins/RegExp', 'test/annexB/built-ins/RegExp', 'test/language/literals/regexp',
                'test/annexB/language/literals/regexp',
                ...['match', 'matchAll', 'replace', 'replaceAll', 'search', 'split']
                  .map(n => 'test/built-ins/String/prototype/' + n)];
  const result = [];
  const all = new Set();
  let ran = 0;
  for (const d of dirs) {
    for (const file of walk(path.join(dir, d), [])) {
      const rel = path.relative(dir, file);
      if (rel.includes('property-escapes/generated')) continue;   // huge loops over every code point
      const source = fs.readFileSync(file, 'utf8');
      const fm = frontmatter(source);
      const found = [];
      const record = (p, f, input, lastIndex) => {
        if (found.length >= 30) return;
        if (typeof p !== 'string' || typeof f !== 'string' || p.length > 300) return;
        if (input !== null && (typeof input !== 'string' || input.length > 300)) return;
        if (!Number.isInteger(lastIndex) || lastIndex < 0) return;
        if (input !== null && lastIndex > input.length) return;
        const key = JSON.stringify([p, f, input, lastIndex]);
        if (all.has(key)) return;
        all.add(key);
        found.push([p, f, input, lastIndex]);
      };
      if (fm.negative) {
        // a regular expression literal that must not parse
        for (const line of source.replace(/\/\*[\s\S]*?\*\//g, '').split('\n')) {
          const m = /^\s*\/(.+)\/([a-z]*);?\s*$/.exec(line);
          if (m && !line.trim().startsWith('//')) record(m[1], m[2], null, 0);
        }
      } else if (!fm.flags.includes('async') && !fm.flags.includes('module')) {
        const context = vm.createContext({ __record: record, print() {}, console: { log() {} } });
        const prelude = `
          (function () {
            var record = __record, exec = RegExp.prototype.exec, Original = RegExp;
            RegExp.prototype.exec = function (s) {
              try {
                if (typeof s === 'string') {
                  var d = Object.getOwnPropertyDescriptor(this, 'lastIndex');
                  record(this.source, this.flags, s, d && typeof d.value === 'number' ? d.value : 0);
                }
              } catch (e) {}
              return exec.apply(this, arguments);
            };
            globalThis.RegExp = new Proxy(Original, {
              construct: function (target, args, newTarget) {
                try { if (typeof args[0] === 'string') record(args[0], args[1] === undefined ? '' : args[1], null, 0); } catch (e) {}
                return Reflect.construct(target, args, newTarget === globalThis.RegExp ? target : newTarget);
              }
            });
          })();`;
        try {
          vm.runInContext(prelude, context);
          for (const inc of ['assert.js', 'sta.js', ...fm.includes]) vm.runInContext(harness(inc), context, { timeout: 5000 });
          vm.runInContext((fm.flags.includes('onlyStrict') ? '"use strict";\n' : '') + source, context, { timeout: 5000 });
        } catch (e) { /* what was recorded before the failure still counts */ }
        ran++;
      }
      for (const c of found) result.push(c);
    }
  }
  // drop what this Node cannot even take as the lastIndex of a match
  fs.writeFileSync(test262File, '[\n' + result.map(c => asciiJSON(c)).join(',\n') + '\n]\n');
  console.error(`test262: ran ${ran} tests, ${result.length} cases -> ${test262File}`);
}
function asciiJSON(value) {
  return JSON.stringify(value).replace(/[\u007f-￿]/g,
    c => '\\u' + c.charCodeAt(0).toString(16).padStart(4, '0'));
}

// ---- the corpus

const at = process.argv.indexOf('--test262');
if (at >= 0) extractTest262(process.argv[at + 1]);

for (const [p, f, ...inputs] of corpus.cases) {
  for (const input of inputs) {
    add(p, f, input, 0, 4);
    if (input.length > 1) add(p, f, input, 1, 0);
    if (input.length > 2) add(p, f, input, input.length, 0);
  }
}
const counts = { hand: out.length };
for (const p of corpus.syntax) {
  for (const f of corpus.flagSets) {
    add(p, f, null, 0, 0);
    add(p, f, corpus.probe, 0, 2);
  }
}
counts.syntax = out.length - counts.hand;
{
  const lisp = fs.readFileSync(path.join(root, 'src', 'regex', 'unicode-data.lisp'), 'utf8');
  const re = /\(:(binary|gc|script) \(([^)]*)\)/g;
  let m;
  while ((m = re.exec(lisp))) {
    const names = m[2].split(/\s+/).map(s => JSON.parse(s));
    names.forEach((name, i) => {
      const exprs = m[1] === 'binary' ? [name]
        : m[1] === 'gc' ? [name, 'gc=' + name, 'General_Category=' + name]
        : ['sc=' + name, 'scx=' + name, 'Script=' + name, 'Script_Extensions=' + name];
      exprs.forEach((expr, j) => {
        // the whole string for the first spelling; the others only compile
        if (i === 0 && j <= 1) {
          add(`\\p{${expr}}+`, 'u', corpus.propertyProbe, 0, 12);
          add(`\\P{${expr}}+`, 'u', corpus.propertyProbe, 0, j === 0 ? 6 : 0);
          if (j === 0) add(`[\\p{${expr}}--\\p{ASCII}]+`, 'v', corpus.propertyProbe, 0, 2);
        } else {
          add(`\\p{${expr}}`, 'u', corpus.propertyProbe, 0, 0);
        }
      });
    });
  }
}
counts.properties = out.length - counts.hand - counts.syntax;
if (fs.existsSync(test262File)) {
  for (const [p, f, input, lastIndex] of JSON.parse(fs.readFileSync(test262File, 'utf8'))) {
    if (/[^dgimsuvy]/.test(f)) { add(p, f, null, 0, 0); continue; }
    add(p, f, input, lastIndex, 0);
  }
}
counts.test262 = out.length - counts.hand - counts.syntax - counts.properties;

// ---- random patterns over a small alphabet, so that the pieces interact
{
  const option = (name, fallback) => {
    const i = process.argv.indexOf(name);
    return i >= 0 ? Number(process.argv[i + 1]) : fallback;
  };
  let seed = option('--seed', 1) >>> 0;
  const random = n => {           // mulberry32
    seed = (seed + 0x6D2B79F5) >>> 0;
    let t = seed;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) % n;
  };
  const pick = list => list[random(list.length)];
  const atoms = ['a', 'b', 'c', 'a', 'b', '.', '[ab]', '[^a]', '[a-c]', '\\w', '\\W', '\\d', '\\s', '\\b', '\\B', '^', '$',
                 '\\1', '\\2', '\\3', '\\k<n>', '', 'A', '\\n', '[^]', '\ud83d\ude00', '\\ud83d', '\\ude00', '\u017f', 'k'];
  const quantifiers = ['*', '+', '?', '*?', '+?', '??', '{2}', '{0,2}', '{1,3}', '{2,}', '{1,2}?', '{0}', '{0,1}?', '{3,}?'];
  let groups, named;
  function term(depth) {
    let t;
    const k = random(depth > 3 ? 4 : 16);
    if (k < 4) t = pick(atoms);
    else if (k < 6) t = pick(['a', 'b', 'c']);
    else if (k < 9) { groups++; t = '(' + alternation(depth + 1) + ')'; }
    else if (k < 10) t = '(?:' + alternation(depth + 1) + ')';
    else if (k < 11) t = '(?=' + alternation(depth + 1) + ')';
    else if (k < 12) t = '(?!' + alternation(depth + 1) + ')';
    else if (k < 13) t = '(?<=' + alternation(depth + 1) + ')';
    else if (k < 14) t = '(?<!' + alternation(depth + 1) + ')';
    else if (k < 15) { if (named) t = 'c'; else { named = true; groups++; t = '(?<n>' + alternation(depth + 1) + ')'; } }
    else t = pick(['(?i:', '(?-i:', '(?s:', '(?m:']) + alternation(depth + 1) + ')';
    if (random(3) === 0) t += pick(quantifiers);
    return t;
  }
  function sequence(depth) {
    let s = '';
    for (let n = 1 + random(4); n > 0; n--) s += term(depth);
    return s;
  }
  function alternation(depth) {
    let s = sequence(depth);
    while (random(4) === 0) s += '|' + sequence(depth);
    return s;
  }
  const letters = ['a', 'b', 'c', 'a', 'b', 'a', 'A', 'B', ' ', '\n', '1', '\ud83d\ude00', '\ud83d', '\ude00', '\u017f', 'K', '\u212a'];
  const flagSets = ['', '', '', 'i', 'm', 's', 'u', 'iu', 'y', 'imsu', 'v', 'iv', 'ms'];
  const before = out.length;
  for (let n = option('--fuzz', 1500); n > 0; n--) {
    groups = 0; named = false;
    const p = alternation(0), f = pick(flagSets);
    if (p.length > 100) { n++; continue; }
    let input = '';
    for (let k = random(9); k > 0; k--) input += pick(letters);
    add(p, f, input, 0, 2);
    if (random(4) === 0 && input.length) add(p, f, input, 1 + random(input.length), 0);
  }
  counts.random = out.length - before;
  // ... and pieces of syntax in any order, mostly for the errors
  const pieces = ['(', ')', '[', ']', '{', '}', '\\', '^', '$', '-', '?', '*', '+', '|', '.', ',', '<', '>', '=', '!', ':',
                  'a', 'b', '1', '2', '0', '8', 'k', 'u', 'x', 'c', 'p', 'q', 'd', 'w', 'n', 'i', 'L', '&', '_', '/',
                  '(?', '(?:', '(?<', '(?<n>', '\\k<n>', '\\1', '{1', '{1,2}', '[^', '\\u', '\\u{', '\\p{', '\\q{', '--', '&&',
                  '\\c', '\\x4', '\\0', '\\b', 'a-', '\\d', '(?=', '(?<=', '(?i', '-i:', 'L}', '=', 'sc='];
  const soup = out.length;
  for (let n = option('--fuzz', 1500); n > 0; n--) {
    let p = '';
    for (let k = 1 + random(7); k > 0; k--) p += pick(pieces);
    const f = pick(['', '', 'u', 'v', 'i', 'iv']);
    add(p, f, null, 0, 0);
    add(p, f, corpus.probe, 0, 0);
  }
  counts.pieces = out.length - soup;
}

// inputs are shared: a case holds the index of its input in "inputs\"
const inputs = [];
const inputIndex = new Map();
for (const c of out) {
  if (c[2] === null) continue;
  if (!inputIndex.has(c[2])) { inputIndex.set(c[2], inputs.length); inputs.push(c[2]); }
  c[2] = inputIndex.get(c[2]);
}
const outAt = process.argv.indexOf('--out');
const target = outAt >= 0 ? process.argv[outAt + 1] : path.join(root, 'tests', 'data', 'regex-cases.json');
fs.writeFileSync(target, '{"inputs": [\n' + inputs.map(asciiJSON).join(',\n') +
                 '\n],\n"cases": [\n' + out.map(asciiJSON).join(',\n') + '\n]}\n');
console.error(`${out.length} cases ${JSON.stringify(counts)} -> ${target}`);
