# パッケージとファイル

ソースを「1 つのファイルが 1 つのパッケージを定義する」形に、部品ごとに段階的に移している。
この文書はその決まりと、どこまで移したかを書く。

## clysm と package-inferred-system

clysm は同梱の ASDF(本物)でシステムを読むので、ASDF の `package-inferred-system` をそのまま使える。
`clysm build`(`scripts/test-clysm`、`scripts/clysm-build` が使う)も、主システムが package-inferred で、
同じ `.asd` に `:components` で並べた従来のシステムが混ざっていても読める(SBCL と clysm の両方で確かめた)。
ファイルごとのシステムになっても、`clysm build` は全体を 1 つのモジュールにまとめるので、ファイルの間の呼び出しは遅くならない。

## 決まり

- **名前はパスから付ける。** `src/css/cascade.lisp` のパッケージは `clairn/css/cascade`。
  package-inferred-system ではパッケージ名がそのままシステム名になる(主システム `clairn` の `:pathname` が `src/`)。
- **ファイルの先頭で `defpackage` し、すぐ `in-package` する。** ほかのファイルで `in-package` しない。
- **`:use` は `:cl` と `:clairn.util` だけ。** ほかのパッケージの名前は `:import-from` で一つずつ書く。
  ほかのファイルが使う名前は `:export` する。ASDF は `:use` と `:import-from` から依存を読み取るので、
  `:serial t` や `:depends-on` は書かない(パッケージの接頭辞 `pkg:name` だけで参照すると依存が読まれない)。
- **部品の入口は `src/<部品>.lisp`(パッケージ `clairn/<部品>`)。** 部品の外が使う名前を中のファイルから
  `:import-from` して `:export` し直すだけで、コードは書かない。今までの名前(`clairn.encoding` など)は
  入口の `:nicknames` に残すので、呼ぶ側はそのまま動く。呼ぶ側を新しい名前に直し終えたら nickname を消してよい。
- **まだ移していない部品は今の形のまま。** `clairn.asd` に `:components` で並べ、移した部品は
  `:depends-on` に入口の名前(`"clairn/encoding"`)で書く。移した部品が使う、まだ移していないパッケージは
  `register-system-packages` でシステムの名前を教える(例: `clairn.util` は `"clairn/util"`)。
  名前を `:import-from` できないとき(同じ名前をそのファイルでも定義するなど)は、接頭辞 `pkg:name` のまま参照し、
  依存だけを名前のない `(:import-from :pkg)` で書く(例: `src/crypto/hash.lisp` の `clairn.platform`)。
- **部品の中の名前を外から `::` で使っていたら**(テストなど)、入口ではなく、定義しているファイルのパッケージで書く
  (`clairn/crypto/aes::aes-expand-key`)。入口は外に見せる名前だけを持つ。
- **生成するファイル**(`tables.lisp` など)は、生成するスクリプトが `defpackage` も出す。
- `scripts/lint` の「`clairn.util` の名前を定義しない」の検査はそのまま使う(各ファイルのパッケージも
  `clairn.util` を `:use` するので、意味は変わらない)。

## 移す手順(1 部品)

1. 部品のファイルごとに `defpackage` を書き、`in-package` を直す。`package.lisp` は消し、入口 `src/<部品>.lisp` を作る。
2. 関数の中身は変えない。ファイルの間でコードを動かさない(必要なら別のコミット)。
3. `clairn.asd` から部品の `:components` を消し、使っていたシステムの `:depends-on` に入口を書く。
4. `scripts/test-sbcl`、`scripts/test-clysm`、`scripts/lint`、`scripts/check-layout-tests`、`scripts/clysm-build` を通す。

順は葉から根へ: encoding、bidi、compress、crypto、regex、url/json/util、net、html、canvas、css、layout、paint、js、script。
`src/browser/` と `src/main.lisp`(アプリケーションの層)は、コアとアプリの層を分ける担当が同じ決まりで移すので、この作業では触らない。
テスト(`tests/`)は本体が終わってから同じ形にする。

## 移した部品

| 部品 | 入口 | 備考 |
|------|------|------|
| encoding | `clairn/encoding`(nickname `clairn.encoding`) | `src/util.lisp` を `clairn/util` システムに分けた |
| bidi | `clairn/bidi`(nickname `clairn.bidi`) | |
| compress | `clairn/compress`(nickname `clairn.compress`) | `gen-brotli-data.py` が `defpackage` を出す |
| crypto | `clairn/crypto`(nickname `clairn.crypto`) | `clairn/crypto` の従来のシステムを消した。`clairn.platform` は `"clairn/core"` に登録 |
| regex | `clairn/regex`(nickname `clairn.regex`) | `gen-regex-unicode.js` が `defpackage` を出す。`clairn/core` に依存しなくなった(`clairn.util` だけ) |
| util、url、json | `clairn/util`、`clairn/url`、`clairn/json`(nickname `clairn.util` など) | 1 ファイルの部品なので、ファイルがそのまま入口。`clairn/util` の従来のシステムは消した(`register-system-packages` は残す)。`clairn/core` は `clairn/url` と `clairn/json` に依存する |
| net | `clairn/net`(nickname `clairn.net`) | `clairn/core` の `:components` から外した。`clairn/core-tests`、`clairn/script`、`clairn` が `"clairn/net"` に依存する。`gen-public-suffixes` が `defpackage` を出す。`src/browser/loader.lisp` が `clairn.net::as-url` を使うので、入口は `as-url` を export せずに import している(browser を移すときに `clairn/net/fetch::as-url` に直して消す) |
| html | `clairn/html`(nickname `clairn.html`) | 従来のシステム `clairn/html` は消した(package-inferred の入口がその名前になる)。`clairn.dom` と `clairn.stages` は `"clairn/core"` に登録。`gen-html-entities.py` が `defpackage` を出す |
| canvas | `clairn/canvas`(nickname `clairn.canvas`) | 従来のシステム `clairn/canvas` は消した。`color-paint` を `context.lisp` から `raster.lisp` へ移した(`filter` と `context` が使い、循環を避けるため)。`clairn.css` は `"clairn/css"` に登録(css を移すまで接頭辞のまま参照)。`src/script/canvas.lisp` の `canvas-gradient` などの型は `clairn/canvas/context::` で書く |
| media | `clairn/media`(nickname `clairn.media`) | 新しく package-inferred で書いた(WebM と MP4 の demuxer)。`clairn/script` が依存する
| css | `clairn/css`(nickname `clairn.css`) | 従来のシステム `clairn/css` は消した(`register-system-packages` は残す)。循環を切るため先にコードを動かした(a8ef5c8): `p-position` を `properties` から `values` へ、カスタムプロパティと `var()` を `cascade` から新しい `vars.lisp` へ、要素のスタイルの計算を `cascade` から新しい `style.lisp` へ、スクリプトのアニメーションと一覧とフレームを `animation` から新しい `animation-api.lisp` へ(`registered-properties` は `cascade` に残す)。`clairn.dom:`、`clairn.platform:`、`clairn.stages:` は接頭辞のまま参照し、名前のない `(:import-from ...)` で依存を書く。ファイルの途中の `(export ...)` は消して `defpackage` の `:export` に移した(古い export の `complex` は `cl:complex` なので落とした)。`defprops` は `+名前+` の定数を自分で export する。部品の外の `clairn.css::`(script、canvas、layout、paint、tests と browser の 1 か所)は定義しているファイルのパッケージで書く |
| js | `clairn/js`(nickname `clairn.js`) | 従来のシステム `clairn/js` は消した。コードは動かさず、循環は前方宣言で切った(下の「js の循環の切り方」)。`stubs.lisp`(中身なし)は消した。`api.lisp` の `(export ...)` は消して入口の `:export` に移した。`gen-js-unicode.py` と `gen-js-unicode-id.py` が `defpackage` を出す。`clairn.platform:` と `clairn.regex:` は接頭辞のまま参照し、名前のない `(:import-from ...)` で依存を書く(`clairn/encoding` の名前は import)。部品の外の `clairn.js::`(script、tests/js、`scripts/test262.lisp` など)は定義しているファイルのパッケージで書く |

## js の循環の切り方

ファイルの間の参照を機械的に集めると(各ファイルの定義と、ほかのファイルが使う名前を突き合わせる)、
`unicode` から `api` までのほぼ全部が一つの強連結成分になる。局所変数やスロットの名前(`key`、`code`、`scope` など)の
誤検出を除くと、本当の後ろ向きの参照は 14 のファイルから 47 の関数で、どれも「先に読むファイルが後で定義する関数を呼ぶ」形だった
(`objects` が `convert` の `to-number` や `function` の `throw-type-error` を、`compile-core` が `compile-expr` などを呼ぶ相互再帰)。

- **前方宣言で切る。** 後で定義する関数を最初に呼ぶファイルが、その名前を `:export` する
  (`defpackage` に「Forward declarations」の注釈を付けて別の `:export` に分けてある)。定義するファイルはその名前を
  前のファイルから `:import-from` して `defun` する。呼び出しの形も実行時のコストも今と同じで(シンボルが同じなので
  inline の宣言もそのまま効く)、ファイルの依存はすべて前を向く。ASDF が読む順は今までの `:serial` の順と同じ
  (例外は `types` で、`unicode` が型 `js-string` を使うので先に読む。`types` はどこにも依存しない)。
  関数を動かすやり方は、相互再帰(objects と convert と function、compile-* と module など)が切れないので取らなかった。
  総称関数や `defvar` の関数も、呼び出しの形とコストが変わるので取らなかった。
- **定義のない共有の名前もシンボルを同じに保つ。** 番兵(`%absent`、`%hole`、`%js-throw`、`%thrown`、`%tdz`、`%return` など)は
  最初に使うファイルが export し、ほかのファイルが import する。`function.lisp` の `native` マクロが捕まえる変数(`%a0`〜`%a3`、
  `%argc`、`%rest`、`%fn`)とラムダリストの印(`&args`、`&argc`、`&fn`、`&rest-from`)、`compile-core` のマクロが束縛する
  `env`、`e`、`obj` も同じ(マクロを使うファイルだけが import する)。
- 二つのファイルが定義する名前(`types` の型と `api` の関数 `js-string`、`js-number`、`js-symbol`、`types` の構造体と
  `objects` の関数 `js-set`)は、後のファイルが前のファイルから import する。
- 確かめたこと: SBCL のコンパイルの警告が移す前と同じ(未定義の関数や変数はない)、`*realm-initializers*` の順が同じ、
  `gen-js-unicode*.py` の出力が今のファイルと同じ。

## 次の部品(layout)の注意

- ファイルの間の相互再帰が多い。関数を動かすだけでは循環を切れないので、css と違うやり方が要る
  (呼ぶ側を引数や総称関数、`defvar` に入れた関数で受け取る、または相互再帰するファイルを一つのパッケージにまとめるなど)。
  - `block` が `inline`、`intrinsic`、`table`、`flex`、`grid`、`dump`、`stacking` の関数を使う。
  - `box` が `block` の `fixed-containing-block-p` を使う。`tree` が `block` の `*quirks*`、`intrinsic`、`table` を使う。
  - `inline` が `intrinsic`、`table`、`flex` を使い、`intrinsic` が `table`、`flex`、`grid` を使う。`flex` が `grid` を、`dump` が `stacking` を使う。
- 循環の候補は、各ファイルの定義(`defun`、`defvar`、`defstruct` の関数と `:conc-name`、`:include`)を集め、
  ほかのファイルが使う名前のうち後に読むファイルで定義しているものを拾うと出せる(局所変数の名前の誤検出に注意)。
- `/tmp` が一杯のとき `scripts/check-layout-tests` は全部 FAIL になる(Chrome が書けない)。`TMPDIR` をほかのボリュームに向けて走らせる。
