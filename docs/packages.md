# パッケージとファイル

ソース(`src/`、`app/`、`stele/`)もテスト(`tests/`)も、「1 つのファイルが 1 つのパッケージを定義する」形で書き、
ASDF の `package-inferred-system` で読む。この文書はその決まりと、部品ごとに移したときに決めたことを書く。

## clysm と package-inferred-system

clysm は同梱の ASDF(本物)でシステムを読むので、ASDF の `package-inferred-system` をそのまま使える。
`clysm build`(`scripts/test-clysm`、`scripts/clysm-build` が使う)も、主システムが package-inferred で、
同じ `.asd` に `:components` で並べた従来のシステムが混ざっていても読める(SBCL と clysm の両方で確かめた)。
ファイルごとのシステムになっても、`clysm build` は全体を 1 つのモジュールにまとめるので、ファイルの間の呼び出しは遅くならない。

## 決まり

- **名前はパスから付ける。** `src/css/cascade.lisp` のパッケージは `clairn/css/cascade`。
  package-inferred-system ではパッケージ名がそのままシステム名になる(主システム `clairn` の `:pathname` が `src/`)。
  ほかのディレクトリも同じで、主システムごとに `.asd` がある: `app/` は `clairn-app`(`clairn-app.asd`、`clairn-app/tabs`)、
  `stele/` は `stele`(`stele.asd`、`stele/backend`)、`tests/` は `clairn-tests`(`clairn-tests.asd`、`clairn-tests/js/api`)。
- **ファイルの先頭で `defpackage` し、すぐ `in-package` する。** ほかのファイルで `in-package` しない。
- **`:use` は `:cl` と `:clairn/util` だけ。** ほかのパッケージの名前は `:import-from` で一つずつ書く。
  ほかのファイルが使う名前は `:export` する。ASDF は `:use` と `:import-from` から依存を読み取るので、
  `:serial t` や `:depends-on` は書かない(パッケージの接頭辞 `pkg:name` だけで参照すると依存が読まれない)。
- **部品の入口は `src/<部品>.lisp`(パッケージ `clairn/<部品>`)。** 部品の外が使う名前を中のファイルから
  `:import-from` して `:export` し直すだけで、コードは書かない。nickname は付けない(移行のときの
  `clairn.encoding` などの古い名前は、呼ぶ側を直して消した)。
- **主システム `clairn` は `:components` を持たない。** `:depends-on` に入口の名前(`"clairn/browser"`、
  `"clairn/main"` など)を書くだけ。
  名前を `:import-from` できないとき(同じ名前をそのファイルでも定義するなど)は、接頭辞 `pkg:name` のまま参照し、
  依存だけを名前のない `(:import-from :pkg)` で書く(例: `src/crypto/hash.lisp` の `clairn/platform`)。
- **部品の中の名前を外から `::` で使っていたら**(テストなど)、入口ではなく、定義しているファイルのパッケージで書く
  (`clairn/crypto/aes::aes-expand-key`)。入口は外に見せる名前だけを持つ。
- **生成するファイル**(`tables.lisp` など)は、生成するスクリプトが `defpackage` も出す。
- `scripts/lint` が「`clairn/util` の名前を定義しない」を検査する(各ファイルのパッケージが `clairn/util` を `:use` するため)。

## ファイルや部品を足すとき

1. ファイルの先頭に `defpackage` を書き、名前はパスから付ける。使う名前を `:import-from` し、ほかのファイルが使う名前を `:export` する。
2. 部品の外が使う名前は、入口 `src/<部品>.lisp` の `:import-from` と `:export` にも足す。新しい部品は入口を作り、
   使うシステム(主システム `clairn` か `clairn/core`)の `:depends-on` に入口を書く。
3. 読む順の先のファイルが後のファイルの関数を使うときは、下の「循環の切り方」のどれか(多くは前方宣言)で切る。
4. `scripts/test-sbcl`、`scripts/test-clysm`、`scripts/lint`、`scripts/check-layout-tests`、`scripts/clysm-build` を通す。

テストのファイルを足すときは、下の「テスト」の決まりに従い、`clairn.asd` のテストのシステムの `:depends-on` に足す。

## テスト

`tests/` のファイルも 1 ファイル 1 パッケージで、package-inferred のシステム `clairn-tests`(`clairn-tests.asd`、
`:pathname "tests/"`)が読む。`tests/js/api.lisp` のパッケージは `clairn-tests/js/api`。

- **`clairn.asd` のテストのシステムは名前を残す。** `clairn/core-tests`、`clairn/html-tests`、`clairn/js-tests`、`clairn/tests`、
  `clairn/app-tests`、`clairn/stele-tests` などは scripts(`test-sbcl`、`test-clysm`、`test-native`)が使うので、
  中身を「テストする部品と、ファイルのシステムを実行する順に並べた `:depends-on`」にした
  (`(:feature (:or :sbcl :clysm-native) "clairn-tests/browser/gpu")` のように条件も書ける)。
  ファイルの依存はすべて前を向くので、ASDF が読む順は並べた順のままで、`deftest` が `*tests*` に登録する順も変わらない
  (`scripts/run-shards` のプロセスへの分け方はこの順で決まる)。
- **`.asd` を分けた理由。** ASDF は `clairn-tests/js/api` を主システム `clairn-tests` の `.asd`(`clairn-tests.asd`)から探す。
  `clairn.asd` の中に置くと、`clairn.asd` を先に読んでいないときに見つからない(`clairn-app.asd` と同じ)。
  `clairn-tests.asd` は Clairn のパッケージの登録のために `(find-system "clairn" nil)` で `clairn.asd` を読ませる。
  clysm の `--asd clairn.asd` は同じディレクトリの `.asd` をすべて読む。
- **アプリと Stele のテストも同じシステムに置く**(`clairn-tests/app/window`、`clairn-tests/stele/backend`)。
  依存の向きはファイルの `defpackage` が決めるので、コアのテストがアプリや Stele を読むことはない。
  `scripts/lint` の検査(`tests/app/` と `tests/stele/` のほかに `clairn-app/`、`stele/` を書かない)もそのまま効く。
- **`:use` は `:cl` と `:clairn/test`(`deftest`、`is`、`is-equal`)、もとから使っていたファイルは `:clairn/util`。**
  テストする部品の名前は `:import-from` で一つずつ書く(前は `:use :clairn.js` などだった)。
  接頭辞(`clairn/js/realm::make-realm` など)だけで使うパッケージは、名前のない `(:import-from ...)` で依存を書く。
  ホストごとのファイル(`clairn/platform/sbcl-font::` など)を接頭辞で使うときは、依存は `:clairn/platform` にする
  (入口が features でホストのファイルを読むので、clysm で SBCL のファイルを読もうとしない)。
- **共有のパッケージはなくした。** 前は部品ごとに 1 つのパッケージ(`clairn.js.tests`、`clairn.script.tests`、
  `clairn.browser.tests` など)を多くのファイルが `in-package` していた。`tests/js/package.lisp`(`defpackage` だけ)は消し、
  `tests/script/package.lisp`(`make-test-window`、`js`、`js-all`)は `tests/script/support.lisp` にした。
  ほかのファイルの補助(`tests/js/engine.lisp` の `js`、`tests/browser/window.lisp` の `open-test-browser`、
  `tests/html/tokenizer.lisp` の `read-test-file` など)は、定義するファイルが export し、使うファイルが import する。
  読む順の先のファイルが後のファイルの補助を使うところは、src と同じく前方宣言にした(3 つ: `tests/js/unicode.lisp` の `js`、
  `tests/regex/cases.lisp` の `match`、`tests/browser/window.lisp` の `page-pixel`)。
- **テストの名前。** `deftest` は関数を定義し、`*tests*` に `pushnew` する(シンボルで区別する)。ファイルごとのパッケージになったので、
  別のファイルの同じ名前のテストはもう衝突しない(移す前に同じパッケージの中に同じ名前はなかったので、本数は変わらない)。
  失敗の表示はパッケージを付けない名前(`~A`)。`run-tests` の `:package` はテストのパッケージで絞る(今は使っていない)。
- 移すときは、古いパッケージで全部を読んだ SBCL で、各ファイルのフォームを SBCL、clysm、ネイティブ版の features で読み、
  使う名前とその定義のファイル(`sb-introspect`)を突き合わせて `defpackage` を作った。テストの中身は変えていない
  (古いテストのパッケージの接頭辞 `clairn.browser.tests::open-test-browser` などだけを、定義するファイルのパッケージに直した)。

## 部品ごとに決めたこと

部品ごとに移したときに決めたことと、入口の名前。

| 部品 | 入口 | 備考 |
|------|------|------|
| encoding | `clairn/encoding`(nickname `clairn.encoding`) | `src/util.lisp` を `clairn/util` システムに分けた |
| bidi | `clairn/bidi`(nickname `clairn.bidi`) | |
| compress | `clairn/compress`(nickname `clairn.compress`) | `gen-brotli-data.py` が `defpackage` を出す |
| crypto | `clairn/crypto`(nickname `clairn.crypto`) | `clairn/crypto` の従来のシステムを消した。`clairn.platform` は `"clairn/core"` に登録 |
| regex | `clairn/regex`(nickname `clairn.regex`) | `gen-regex-unicode.js` が `defpackage` を出す。`clairn/core` に依存しなくなった(`clairn.util` だけ) |
| util、url、json | `clairn/util`、`clairn/url`、`clairn/json`(nickname `clairn.util` など) | 1 ファイルの部品なので、ファイルがそのまま入口。`clairn/util` の従来のシステムは消した(`register-system-packages` は残す)。`clairn/core` は `clairn/url` と `clairn/json` に依存する |
| net | `clairn/net`(nickname `clairn.net`) | `clairn/core` の `:components` から外した。`clairn/core-tests`、`clairn/script`、`clairn` が `"clairn/net"` に依存する。`gen-public-suffixes` が `defpackage` を出す。`src/browser/loader.lisp` の `as-url` は `clairn/net/fetch::as-url` で書く(入口は持たない) |
| html | `clairn/html`(nickname `clairn.html`) | 従来のシステム `clairn/html` は消した(package-inferred の入口がその名前になる)。`clairn.dom` と `clairn.stages` は `"clairn/core"` に登録。`gen-html-entities.py` が `defpackage` を出す |
| canvas | `clairn/canvas`(nickname `clairn.canvas`) | 従来のシステム `clairn/canvas` は消した。`color-paint` を `context.lisp` から `raster.lisp` へ移した(`filter` と `context` が使い、循環を避けるため)。`clairn.css` は `"clairn/css"` に登録(css を移すまで接頭辞のまま参照)。`src/script/canvas.lisp` の `canvas-gradient` などの型は `clairn/canvas/context::` で書く |
| media | `clairn/media`(nickname `clairn.media`) | 新しく package-inferred で書いた(WebM と MP4 の demuxer)。`clairn/script` が依存する
| css | `clairn/css`(nickname `clairn.css`) | 従来のシステム `clairn/css` は消した(`register-system-packages` は残す)。循環を切るため先にコードを動かした(a8ef5c8): `p-position` を `properties` から `values` へ、カスタムプロパティと `var()` を `cascade` から新しい `vars.lisp` へ、要素のスタイルの計算を `cascade` から新しい `style.lisp` へ、スクリプトのアニメーションと一覧とフレームを `animation` から新しい `animation-api.lisp` へ(`registered-properties` は `cascade` に残す)。`clairn.dom:`、`clairn.platform:`、`clairn.stages:` は接頭辞のまま参照し、名前のない `(:import-from ...)` で依存を書く。ファイルの途中の `(export ...)` は消して `defpackage` の `:export` に移した(古い export の `complex` は `cl:complex` なので落とした)。`defprops` は `+名前+` の定数を自分で export する。部品の外の `clairn.css::`(script、canvas、layout、paint、tests と browser の 1 か所)は定義しているファイルのパッケージで書く |
| core(stages、test、platform、dom、loop) | `clairn/stages`、`clairn/test`、`clairn/dom`、`clairn/loop`、`clairn/platform`(nickname `clairn.stages` など) | 1 ファイルの部品(stages、test、dom、loop)はファイルがそのまま入口。従来のシステム `clairn/core` は残し、中身はこれらの入口と url、json、encoding、bidi、compress への依存だけにした(`register-system-packages` は新しいシステムの名前で、古い名前ごとに書く)。`src/platform/` は `package.lisp` を `common.lisp`(`clairn/platform/common`)にし、ほかのファイルも 1 つずつパッケージにした。ホストごとに定義が替わる名前(`sbcl.lisp`、`native.lisp`、`clysm.lisp` や `sbcl-canvas.lisp`、`clysm-canvas.lisp` が同じ名前を定義する)と、後に読むファイルが定義する名前(`sbcl-canvas` が使う `gpu` の `recording` など)は、`common` が export し、定義するファイルも使うファイルも `common` から import する(シンボルは `common` のもの)。そのほかは定義するファイルから import する。どのホストのファイルを読むかは、入口 `src/platform.lisp` と各ファイルの `defpackage` の `#+sbcl`、`#+clysm-native`、`#+(and clysm (not clysm-native))` を付けた名前のない `:import-from` で決める(package-inferred の ASDF は読む Lisp の features で `defpackage` を読むので、SBCL、clysm、ネイティブ版のどれでも合う)。読む順は前と同じ(後のファイルの関数は前と同じく実行時に呼ぶ)。cffi、cl+ssl、sb-bsd-sockets も使うファイルの名前のない `:import-from` で依存にした。`gen-gpu-shaders` が `defpackage` を出す。テストの `clairn.platform::` は定義しているファイルのパッケージ(`clairn/platform/gpu::` など)で書いた。`os-window-p`(`defstruct` が定義する)は Mallet が使っていないと言うので、その 2 つの `defpackage` で抑えた。`native-element` と `wpt` は前から package-inferred(`clairn/native-element`、`clairn/wpt`) |
| layout | `clairn/layout`(nickname `clairn.layout`) | 従来のシステム `clairn/layout` は消した。ファイルの間の循環を二段で切った(下の「layout の循環の切り方」)。`clairn.css` の名前は `clairn/css` から、bidi は `clairn/bidi` から、`clairn.dom` は今の名前のまま `:import-from` する。`clairn.platform:`、`clairn.stages:`、`clairn.native-element:` は接頭辞のまま。古い export の `text-box-string` はどこにも定義がないので落とした。部品の外の `clairn.layout::`(browser、paint、tests)は定義しているファイルのパッケージで書く |
| paint | `clairn/paint`(nickname `clairn.paint`) | 従来のシステム `clairn/paint` は消した。`gradient-color.lisp` は `paint.lisp` を使わないので先に読む。layout の名前は入口 `clairn/layout` から `:import-from` し、入口が出さない名前(`cjk-char-p`、`hit-index`)は `clairn/layout/inline::` のように書く。`sref` は今までどおり paint が自分で定義する |
| js | `clairn/js`(nickname `clairn.js`) | 従来のシステム `clairn/js` は消した。コードは動かさず、循環は前方宣言で切った(下の「js の循環の切り方」)。`stubs.lisp`(中身なし)は消した。`api.lisp` の `(export ...)` は消して入口の `:export` に移した。`gen-js-unicode.py` と `gen-js-unicode-id.py` が `defpackage` を出す。`clairn.platform:` と `clairn.regex:` は接頭辞のまま参照し、名前のない `(:import-from ...)` で依存を書く(`clairn/encoding` の名前は import)。部品の外の `clairn.js::`(script、tests/js、`scripts/test262.lisp` など)は定義しているファイルのパッケージで書く |
| script | `clairn/script`(nickname `clairn.script`) | 従来のシステム `clairn/script` は消した(テストの `clairn/script-tests` はそのまま)。`package.lisp` は `host.lisp`(`clairn/script/host`、構造体 `host` と `window`)にした。コードは動かさず、循環は js と同じく前方宣言で切った(下の「script の循環の切り方」)。`gen-script-prelude` が `prelude-source.lisp` と `indexeddb-source.lisp` の `defpackage` を出す。古い export の `make-scripting-parser`、`run-document-scripts`、`host-resolve-url` はどこにも定義がないので落とした。部品の外の `clairn.script::`(browser、tests、`scripts/wpt-run.lisp`)は、入口が export する名前は `clairn.script:`、ほかは定義しているファイルのパッケージで書く。`scripts/bench-prelude.lisp` は自分のパッケージ(`clairn/scripts/bench-prelude`)を持つ |
| app、stele | `clairn/app`、`clairn/stele`(従来の名前のまま。中身は各ファイルのシステムへの依存だけ) | ファイルは前から 1 ファイル 1 パッケージ(`clairn-app/<ファイル>`、`stele/<ファイル>`)。ASDF は `clairn-app/tabs` を主システム `clairn-app` の `.asd` から探すので、新しい `clairn-app.asd`(package-inferred、`:pathname "app/"`)を置いた(`clairn.asd` の中に置くと、`clairn.asd` を先に読んでいないときに見つからない。clysm の `--asd` は同じディレクトリの `.asd` をすべて読む)。`stele.asd` の `stele` を package-inferred にし、`:pathname` を `stele/` に、フレームワーク(`stele/ui/`)は自分の `:components` の `(:module "ui")` にした(`stele/sexp`、`stele/editor` などの明示のシステムはそのまま先に見つかる。パッケージ `stele/ui` はこれまでどおり `stele` に登録)。`stele/dev` の明示のシステムは消して推論に任せた(`stele/menus` を前は `clairn/stele` 経由で読んでいたので、`dev.lisp` が名前のない import で読む)。2 つの `.asd` は Clairn のパッケージの登録のために `(find-system "clairn" nil)` で `clairn.asd` を読ませる。接頭辞だけで使う移した部品は新しい名前(`clairn/platform`、`clairn/script`、`clairn/browser` など)の名前のない `(:import-from ...)` で書く。`scripts/lint` の「コアがアプリと Stele に依存しない」の検査は `clairn-app/...` と `stele/backend` なども見る |
| browser | `clairn/browser`(nickname `clairn.browser`) | `src/browser/` の 14 のファイルをそれぞれ `clairn/browser/<ファイル>` にした。入口 `src/browser.lisp` が全ファイルを読む順に `:import-from` し、従来の export をそのまま出し直す。コードは動かさず、循環は前方宣言で切った(下の「browser の循環の切り方」)。`document`、`embedder`、`fonts`、`native`、`window` の `(export ...)` は消して `defpackage` の `:export` に移した。`loader.lisp` の `clairn.net::as-url` は `clairn/net/fetch::as-url` に直し、net の入口の import から消した。部品の外(テスト、`stele/`、`scripts/*.lisp`)の `clairn.browser::` は、入口が export しない名前だけ定義しているファイルのパッケージ(`clairn/browser/window::` など)で書いた |
| main、check | `clairn/main`(nickname `clairn`)、`clairn/check` | `src/main.lisp` と `src/check.lisp`。主システム `clairn` は `:components` をなくし、`clairn/core`、`clairn/browser`、`clairn/main`、`clairn/check` に依存するだけにした。パッケージ `clairn` は `"clairn/main"` に登録しない: `(:import-from :clairn)`(`app/commands.lisp`、`app/profile.lisp`、`stele/window.lisp`)は今までどおりシステム `clairn` 全体を読む(`check.lisp` のコマンドも含む)。`stele/window.lisp` の `clairn::element-label` などは `clairn/main::` で書いた |
| 古い名前の nickname | (消した) | 入口に残していた `clairn.util`、`clairn.css` などの nickname 24 個を消し、`src/`、`app/`、`stele/`、`tests/`、`scripts/`、文書の参照を `clairn/util` などに直した。`clairn.asd` の古い名前の `register-system-packages` も消した。パッケージ `clairn`(`clairn/main` の nickname)は主システムの名前なので残す。この表の行は移したときの記録なので古い名前のまま |
| テスト | `clairn/*-tests`(従来の名前のまま。中身はファイルのシステムへの依存) | 上の「テスト」。`clairn-tests.asd`(package-inferred、`:pathname "tests/"`)を置いた |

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

## browser の循環の切り方

`src/browser/` は 1 つのパッケージ(`clairn.browser`)で、読む順の先のファイル(`loader`、`scripting`)が後のファイル
(`window`、`native`、`fonts`、`media`、`svg-*`)の関数を呼んでいた。js と script と同じく **前方宣言** で切った
(後で定義する名前を最初に使うファイルが「Forward declarations」の注釈を付けた別の `:export` に書き、定義するファイルが
そこから `:import-from` して定義する)。前方宣言は 6 つのファイルに 62 個(`loader` の 28、`media` の 20、`svg-text` の 6、
`window` の 4、`embedder` と `scripting` の 2 ずつ)。読む順は従来の `:serial` の順のまま。

- `defstruct` が定義する名前も前方宣言にした(`embedder` が使う `browser-embedder` は `window` の `browser` 構造体の
  アクセサ)。Mallet は使っていない import と言うので、`window.lisp` の `defpackage` で抑えた。
- `define-condition` の名前とアクセサ(`loader` の `download-response`)も定義として集めた。
- 依存の解析は script と同じスクリプトで出した。`let` で束縛するだけの特殊変数(`*svg-css-engine*`、`*load-history-position*`
  など)は使う名前として集まらず、別のシンボルになると動的な束縛が効かなくなる。コンパイルの警告(「lexical binding of
  the symbol」)で見つけ、定義するファイルから import した。
- 確かめたこと: `src/browser/`、`main`、`check` を SBCL でコンパイルしたときの警告が移す前と同じ
  (`loader` の `VIEWPORT`、`window` の inline できない STYLE-WARNING の 2 つ、`media` の `NODE`)。

## script の循環の切り方

`src/script/` も 1 つのパッケージ(`clairn.script`)で、`node` から `interaction` までの多くのファイルが互いの関数を呼んでいた
(`binding` の `node-window` を `node` が、`node` の挿入や削除の処理が `collections`、`observers`、`range`、`loader` などの関数を呼ぶ)。
js と同じく **前方宣言** で切った。後で定義する関数を最初に使うファイルが、それを「Forward declarations」の注釈を付けた別の
`:export` に書き、定義するファイルがそこから `:import-from` して `defun` する。前方宣言は 14 のファイルに 185 個
(多いのは `node` の 69、`html` の 27、`window` の 22、`interaction` の 20)。読む順は従来の `:serial` の順のまま
(入口 `src/script.lisp` がすべてのファイルを順に `:import-from` する)。`*iface-order*` に親のインターフェースから
登録する順や、`defnative` の登録の順が変わらない。

- `definterface` と `defnative` のマクロが束縛する変数 `%this`、`%args`(と `binding` だけが使う `%value`)と、
  パラメータの並びの印 `&args` は、`binding` が export し、それを書くファイルが import する(シンボルが違うとマクロの束縛に当たらない)。
- `host` 構造体の既定値(`default-fetch`、`default-load-image`、`default-frame-response`)も前方宣言(定義は `net` と `window`)。
- 依存の解析は layout と js と同じく、フォームを読んで定義と使う名前を集めるスクリプトで出した(`#+sbcl` と `#+clysm` の両方)。
  局所変数(`window`、`host`、`target`、`event`、`num` など)がほかのファイルの関数や型と同じ名前のとき、
  そのファイルでは局所の名前としか見ず、型(`(declare (type window ...))`、`(:include target)`)や関数としての使い方を落とすことがあった。
  名前の字面でほかのファイルが定義する名前を探し、足りない import を足した(余分に import しても、もとは 1 つのパッケージなので意味は同じ)。
- 確かめたこと: `clairn/script` を SBCL でコンパイルしたときの警告が移す前と同じ(inline できない STYLE-WARNING の 2 つだけ)。

## layout の循環の切り方

`src/layout/` は 1 つのパッケージだったので、ファイルの間の相互再帰が多かった(関数単位の依存のグラフで、7 ファイルにまたがる
73 個の関数の強連結成分が 1 つと、ほかに後のファイルを使う箇所)。二つのコミットで切ってから、パッケージを分けた。

1. **コードを動かす**(5f361cc)。読む順を box、tree、sizing、transform、stacking、dump、intrinsic、block、flex、grid、inline、table、
   vertical、content-visibility に決め、先のファイルが後のファイルの関数を使うとき、その関数を使う一番先のファイルへ動かした
   (動かした関数が使う関数も一緒に)。箱のモデルの補助(辺、高さの制限、縦横比、スクロールバーの溝)と書字方向の述語は新しい
   `sizing.lisp`、変形(2D と 3D の行列、透視、ホモグラフィ)は新しい `transform.lisp` にまとめた。匿名の表の箱を作る部分
   (`fix-table-children` など)は table から tree へ動かした。
2. **フォーマッティングコンテキストの間の相互再帰は `defvar` に入れた関数で切る**(df22144)。ブロックのレイアウトは子の種類ごとに
   flex、grid、inline、table、vertical を呼び、それらはまたブロックのレイアウトを呼ぶ。内在幅(intrinsic)も同じ。
   この再帰は仕様の構造そのものなので、動かしても消えない。先のファイル(`intrinsic`、`block`、`flex`)が
   `(defvar *layout-flex-box* nil)` のように変数を持って `funcall` し、関数を定義するファイルが定義の直後に
   `(setf *layout-flex-box* #'layout-flex-box)` で入れる(18 個。変数の docstring に定義するファイルを書いた)。
   - 総称関数にしなかったのは、呼び分けがすでに `box-kind` の `case` で書かれていて、引数の型で分けられないため。
   - ファイルを一つにまとめなかったのは、block、inline、flex、grid、table、vertical、intrinsic の 7 つ(1 万行を超える)が
     一つになり、ファイルごとのパッケージにする意味がなくなるため。
   - 呼ぶ回数は変わらない(関数を直に呼ぶのが、特殊変数の値を `funcall` するのに変わるだけ)。
   - 変数に入れるだけのファイル(flex、grid、inline、table、vertical)は、ほかのファイルが `:import-from` しないことがあり、
     そのままでは ASDF が読まない。入口 `src/layout.lisp` が名前のない `(:import-from ...)` で読ませる。

依存の解析は、ファイルのフォームを読んで定義(`defun`、`defvar`、`defstruct` の関数と `:conc-name` など)と使う名前を集める
小さなスクリプトで出した(局所変数の名前 `part`、`margin`、`repeat`、paint の `gray` は、同じ名前の関数がほかのファイルにあるので
誤検出になる。分けたあとは別のシンボルになり、意味は変わらない)。各ファイルの `:import-from` と `:export` も同じ集め方で作った。
`#+sbcl` と `#+clysm` の両方の読み方で集める。

`/tmp` が一杯のとき `scripts/check-layout-tests` は全部 FAIL になる(Chrome が書けない)。`TMPDIR` をほかのボリュームに向けて走らせる。
