// Generate tests/data/compress/: sample.txt and its compressed forms (Node zlib, Brotli).
//   node scripts/gen-compress-test-data.mjs tests/data/compress
import zlib from 'zlib'; import fs from 'fs';
const dir = process.argv[2];
const words = ('the of and to in is that for it as was with be by on not he this are or his from at which but have an they ' +
  'you were her she there been one all we their has would when if so no will more what can who about out up said ' +
  'browser document element window layout compression dictionary transform window style table header ' +
  '日本語 の 文字 を 圧縮 する ブラウザ 東京 データ').split(' ');
let x = 2024;
const rnd = (n) => { x = (x * 1103515245 + 12345) & 0x7fffffff; return (x >>> 8) % n; };
const parts = [];
let len = 0;
while (len < 24000) {
  let s;
  const r = rnd(20);
  if (r === 0) s = '\n\n';
  else if (r === 1) s = '<p class="' + words[rnd(words.length)] + '">';
  else if (r === 2) s = ', ';
  else if (r === 3) s = '. The ' + words[rnd(words.length)].toUpperCase() + ' ';
  else if (r === 4) s = String(rnd(100000)) + ' ';
  else s = words[rnd(words.length)] + ' ';
  parts.push(s); len += Buffer.byteLength(s);
}
const bin = Buffer.alloc(3000);
for (let i = 0; i < bin.length; i++) bin[i] = rnd(256);
const raw = Buffer.concat([Buffer.from(parts.join('')), bin, Buffer.from(parts.slice(0, 300).join(''))]);
fs.writeFileSync(`${dir}/sample.txt`, raw);
const q = (n, extra = {}) => ({ params: { [zlib.constants.BROTLI_PARAM_QUALITY]: n, ...extra } });
fs.writeFileSync(`${dir}/sample.q11.br`, zlib.brotliCompressSync(raw, q(11)));
fs.writeFileSync(`${dir}/sample.q4.br`, zlib.brotliCompressSync(raw, q(4, { [zlib.constants.BROTLI_PARAM_LGWIN]: 10 })));
fs.writeFileSync(`${dir}/sample.q0.br`, zlib.brotliCompressSync(raw, q(0)));
fs.writeFileSync(`${dir}/sample.lw.br`, zlib.brotliCompressSync(raw, q(9, { [zlib.constants.BROTLI_PARAM_LARGE_WINDOW]: 1, [zlib.constants.BROTLI_PARAM_LGWIN]: 26 })));
fs.writeFileSync(`${dir}/sample.gz`, zlib.gzipSync(raw, { level: 9 }));
fs.writeFileSync(`${dir}/sample.zz`, zlib.deflateSync(raw, { level: 1 }));
console.log(fs.readdirSync(dir).map((f) => f + ' ' + fs.statSync(`${dir}/${f}`).size).join('\n'));
