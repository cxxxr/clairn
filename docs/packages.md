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

## 次の部品(css)の注意

- ファイルの間に循環がある。先に読むファイルが後のファイルの関数を呼んでいるので、そのままではファイルごとのパッケージにできない。
  - `container.lisp` が `cascade.lisp` の `substitute-vars`、`substitute-var-text`、`style-custom-property`、
    `style-custom-property-source-text` を使い、`cascade.lisp` は `container.lisp` の `parse-container-prelude` などを使う。
  - `cascade.lisp` が `animation.lisp` の `animated-element-p`、`animate-element-style`、`element-anims`、
    `anim-kind`、`anim-pseudo`、`cancel-anim` を使い、`animation.lisp` は `cascade.lisp` を使う。
  - 先にコードを動かすコミットで循環を切る(例: カスタムプロパティの置き換えを先に読むファイルへ出す)。
- 部品の外が `clairn.css::` で中の名前を使っている(script に約 30、canvas に約 30、tests に約 10、browser に 1)。
  script、canvas、tests は定義しているファイルのパッケージの名前に直す。browser は触らないので、入口が import して残す(net の `as-url` と同じ)。
- `export` の形が各ファイルに散らばっている(`container.lisp`、`media.lisp`、`ua.lisp`、`values.lisp`、`selector.lisp`、`animation.lisp`)。
- ほかの担当がよく変える部品なので、短い時間で移して push する。
