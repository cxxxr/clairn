# JavaScript エンジンと test262

JavaScript エンジン(`src/js/`)を [tc39/test262](https://github.com/tc39/test262) で測った結果。
2026-11-29 の test262(depth 1 の clone)で、SBCL と clysm の両方で実行した。

## 実行のしかた

```sh
export TEST262_DIR=/path/to/test262
scripts/test262-sbcl --by-dir language built-ins annexB    # SBCL、並列、約 1 分
scripts/test262-clysm language built-ins annexB            # clysm、1 プロセス、約 4 分
scripts/test262-sbcl built-ins/Array/prototype/map         # ディレクトリやファイルを指定
```

各ファイルを、フラグが指定しないかぎり sloppy と strict の両方で実行する。下の「実行」は
その1回を数える。ハーネス(`assert.js`、`sta.js`、`includes`)、`flags`
(`onlyStrict`、`noStrict`、`raw`、`async`、`module`)、`negative` を扱う。
テストごとにレルムを作り、ステップの予算(と SBCL ではタイマー)で止まらないテストを打ち切る。

## 結果

| ディレクトリ | パス / 実行 | 率 |
|---|---|---|
| `test/language` | 43158 / 43255 | 99.8% |
| `test/built-ins` | 35335 / 35360 | 99.9% |
| `test/annexB` | 1296 / 1307 | 99.2% |
| 合計 | 79789 / 79922 | 99.8% |

SBCL と clysm で、パスと失敗の一覧は完全に一致する(clysm でも全件を実行した)。

## 除外したもの

`features` に次のものがあるファイルは実行しない(6953 実行分)。

- ゴールに含めないもの: `Temporal`、`Atomics`、`SharedArrayBuffer`、`ShadowRealm`、
  `IsHTMLDDA`、`tail-call-optimization`、`host-gc-required`
- ES2023 より後の提案で実装していないもの: `decorators`、`explicit-resource-management`、
  `import-defer`、`source-phase-imports`、`import-attributes`、`json-modules`、
  `import-text`、`import-bytes`、`uint8array-base64`、`Math.sumPrecise`、`Error.isError`、
  `json-parse-with-source`、`immutable-arraybuffer`、`nonextensible-applies-to-private`、
  `await-dictionary`、`joint-iteration`、`iterator-chunking`、`iterator-includes`、
  `Iterator.prototype.join`、`error-stack-accessor`、`Intl.Era-monthcode`
- `test/intl402` と `test/staging` は対象にしていない(Intl は最小限の実装)。

ES2023 より後でも実装してあるもの(除外していない): イテレータヘルパー、Set のメソッド、
`Array.fromAsync`、`Promise.try`、`RegExp.escape`、正規表現の修飾子と重複する名前付きグループ、
リサイズできる ArrayBuffer、`Float16Array`、`Map.prototype.getOrInsert`。

## 残っている失敗(86 ファイル)

- 別レルムの組み込み関数を呼んだときのレルム(ネイティブ関数は呼び出し側のレルムで動く): 約 10 ファイル
- 識別子の Unicode 17 の文字(表は Unicode 16): 8 ファイル
- 分割代入の代入先がプロパティ参照のときの、イテレータを閉じる順序の細部: 約 15 ファイル
- `with` や eval が作った束縛を、代入の右辺の評価中に削除した場合: 約 10 ファイル
- Annex B の、引数の式がある関数のブロック内関数宣言: 4 ファイル
- モジュールの評価順の細部(トップレベル await と循環)、async ジェネレータの
  `return` のマイクロタスクの回数、`Function.prototype.toString` の細部など: 残り
