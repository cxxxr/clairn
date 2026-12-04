# Clairn

Common Lisp でフルスクラッチ実装する Web ブラウザ。ゴールと前提は `docs/tech-stack.md`。
コアをネイティブの GUI アプリの画面を描くエンジンとしても使う計画(GUI フレームワークと組み合わせる)は `docs/gui-engine.md`。
その仕組みの名前は **Stele**(コマンド `bin/stele`、設定 `stele.sexp`、環境変数 `STELE_*`、パッケージ `stele/...`。使い方は `docs/desktop-apps.md`)。
GUI フレームワークも Clairn にある(`stele/ui/`、`stele.asd` のシステム `stele`、パッケージ `stele/ui`。マニュアルは `docs/stele/`)。

## 動かし方

```sh
scripts/test-sbcl                 # テスト(SBCL。CLAIRN_TEST_JOBS 個のプロセスに分けて並べて動かす。既定 8)
scripts/test-clysm                # テスト(clysm。~/src/clysm/bin/clysm を使う)
scripts/clairn-sbcl fetch URL     # コマンドを SBCL で実行
scripts/clysm-build && scripts/clairn-clysm fetch URL   # clysm でビルドして実行
scripts/native-build && scripts/clairn-native open URL  # clysm のネイティブ版(Node.js なし)でビルドして実行
scripts/test-native               # テスト(clysm のネイティブ版)
scripts/test-stele-ui             # Stele の GUI フレームワーク(stele/ui/)のテスト(clysm で実行。docs/stele/reference も検査)
scripts/ui-sbcl --main '(stele/bench:run)' '' stele/examples/editor.css stele/examples/editor.lisp stele/examples/bench.lisp
                                  # Stele のプログラムを SBCL で動かす(ネイティブのビルドなしに測る、sb-sprof)
```

この 4 つはどれもアプリ(`clairn/app`)まで読む。`test-sbcl` と `test-clysm` の既定は `clairn/app-tests`(コアのテストも含む)、
`clairn-sbcl` と `clysm-build` は実行ファイルと同じ `clairn/app`。コアだけを読むには `scripts/test-sbcl clairn/tests` のようにシステムを渡す。

ネイティブ版(`clysm build --target native`)は SBCL 版と同じ `sbcl-font.lisp`、`sbcl-canvas.lisp`、`sbcl-window.lisp`
(SDL3、FreeType、HarfBuzz、OpenSSL を CFFI で呼ぶ)を使い、SBCL 固有の部分だけを `native.lisp` で置き換える
(feature は `:clysm` と `:clysm-native`)。スレッドは clysm の green thread で、一度に一つだけ動く。
`check-m*` と `layout-diff`(`--native`)は `native` を 3 列目として受け付ける。

テストはリポジトリのルートで実行する(`tests/data/` を相対パスで読む)。

## 決まり

- **clysm と SBCL の両方で動くこと。** 中核のコードは ANSI Common Lisp だけで書く。処理系やホストに依存するものは `src/platform/` に置く(`sbcl.lisp` と `clysm.lisp` が同じ関数を定義する)。
- clysm の fixnum は 31 ビット。ビット演算や乗算で 2^29 を超えうる値を fixnum と宣言しない。
- 文字の大小変換は ASCII だけを対象にする(`clairn.util` の `ascii-downcase` など)。`string-equal` や `char-downcase` を HTML/CSS の名前に使わない。
- 深い再帰を避ける。DOM の走査はループで書く(`do-descendants`)。Wasm のスタックは浅い。
- 入力は `(unsigned-byte 8)` のベクタで受け、`clairn.encoding` でデコードする。ストリームの external-format に頼らない。
- 1 つのファイルが 1 つのパッケージを定義する(`clairn/encoding/decode`、テストは `clairn-tests/js/api` のようにパスから名前を付け、`clairn`、`clairn-app`、`stele`、`clairn-tests` は package-inferred-system)。決まりは `docs/packages.md`。
- 依存ライブラリは増やさない(今は SBCL だけ cl+ssl。圧縮は `src/compress/` に自前で書いている)。
- テストは `clairn.test`(`deftest`、`is`、`is-equal`)で書き、ファイル(`tests/` の下、パッケージ `clairn-tests/<パス>`)を `clairn.asd` の `clairn/tests` の `:depends-on` に加える(アプリのテストは `clairn/app-tests`)。
- 名前の衝突に注意: テスト名は関数として定義されるので、CL のシンボル名(`labels` など)を使わない。
- 区切りごとに main にコミットして push する。コミットメッセージは日本語。

## システムの構成

`clairn.asd` は部品ごとにシステムを分けている(`clairn/core`、`clairn/html`、`clairn/regex`、`clairn/js` と、それぞれの `-tests`)。部品のテストだけを実行できる。

```sh
scripts/test-sbcl clairn/html-tests
scripts/test-clysm clairn/html-tests
```

**コアとアプリはディレクトリごと分かれている**(設計と進み具合は `docs/architecture.md`)。

- コア: `src/`(システム `clairn` と部品)、テストは `tests/`(`tests/app/` を除く。`clairn/tests` など)。
  Web の仕様の動き(取得、パース、DOM、CSS、レイアウト、描画、JavaScript と Web API、入力の扱い)だけを持つ。
  単位は 1 つの閲覧の文脈(`clairn.browser:browser`)。画面のないコマンド(`fetch`、`screenshot`、`eval` など)は `src/main.lisp`。
- アプリ: `app/`(システム `clairn/app`、パッケージ `clairn-app/<ファイル>`)、テストは `tests/app/`(`clairn/app-tests`)。
  タブ、ツールバー、URL の欄、ブラウザのショートカット、倍率の保存、ダウンロードの一覧、ウィンドウのイベントループ、`open` コマンド。
- 依存は「アプリ → コア」の一方向だけ。コアからアプリの関数を呼ばず、ページがコアの外のことを求めるときは
  `embedder` のクロージャ(`src/browser/embedder.lisp`)を通す。`src/` と `tests/`(`tests/app/` 以外)に
  `clairn-app/`、`clairn/app`、`app/` を書かない。`scripts/lint` がこれと `clairn.asd` の依存を検査する。
- アプリの機能は人間の指示なしに足さない。

## スクリプティング

`clairn/script`(`src/script/`)が JavaScript エンジンと DOM をつなぐ。レイアウトやネットワークなど
ブラウザに聞くことは、`host` 構造体のクロージャを通す(`src/browser/scripting.lisp` が与える)。
Web API の周辺部分は `src/script/prelude.js` に JavaScript で書いてある。変えたら
`scripts/gen-script-prelude` で `prelude-source.lisp` を作り直す。

```sh
scripts/clairn-sbcl open URL "click-on .new-todo" "type text" "key Enter" "print-text .todo-list"
scripts/clairn-sbcl eval URL 'document.title'     # スクリプトを実行したページで式を評価する
scripts/clairn-sbcl screenshot URL out.png --nojs # スクリプトを実行しない(M1〜M6 の確認)
scripts/check-m7                                  # TodoMVC を SBCL と clysm で操作して確かめる
scripts/wpt-run                                   # WPT の一部(dom/)を実行する
```

エンジン(`src/js/`)に頼みたいことは `docs/js-engine-requests.md` に書く。

`third_party/html5lib-tests` は submodule(tree-construction が残っている最後のコミット 9329e64 に固定)。

## 共有パッケージの名前

多くのパッケージが `clairn.util` を `:use` している。`clairn.util` が export している名前(`string-suffix-p`、`index`、`concat`、`while` など)と同じ名前の関数、マクロ、型を別のファイルで定義すると、共有の定義を上書きしてしまう。定義する前に名前を確かめ、必要なら `defpackage` で `:shadow` する。`scripts/lint` がこれを検査する。`scripts/lint` は [Mallet](https://github.com/cxxxr/mallet)(`mallet` が PATH にあれば)も `.mallet.lisp` の設定で実行する。コミットのときは `scripts/hooks/pre-commit`(`git config core.hooksPath scripts/hooks` で入れる)が、ステージしたファイルに `scripts/lint` を実行する。コミットの前に `scripts/test-sbcl`(全体)と `scripts/lint` を通す。

## Chrome との比較

レイアウトを変えたら、Chrome と比べて確かめる。小さい再現を `tests/layout/` に置くと `scripts/check-layout-tests` が毎回比べる。

```sh
scripts/layout-diff FILE-OR-URL [-v] [--js] [--relative] [--clysm]   # 全要素の矩形を Chrome と比べる
scripts/check-layout-tests                                           # tests/layout/ の全ページ
python3 scripts/check-readable.py URL [sbcl|clysm] [--js]            # 読めるか(テキスト、重なり、画像、リンク)
scripts/check-m6                                                     # M6 のサイト(JavaScript なし)
scripts/check-m7-sites                                               # 最終ゴールのサイト(JavaScript あり)
node scripts/chrome-ref.mjs eval URL 'JS の式'                        # Chrome 側の値を調べる
```

- スクリプトのあるページは読み込みのたびに内容が変わる(広告、記事)。`--relative` は直前の要素からの相対位置でも比べる。
- 画面のないコマンド(`screenshot`、`rects`、`eval`、`open`)はアニメーションを、終わるものは終わりの状態で、無限に繰り返すものは当てずに描く(結果が時刻によらない。`open` の `live-animations on` で動かす)。`chrome-ref.mjs` の styles、rects、screenshot、eval も Chrome のアニメーションを同じくそろえる(`--live-animations` で外す)。
- CL のシンボルと同じ名前のローカル関数を作らない(`phase` など。SBCL のパッケージロックに当たる)。

## 操作したときの不具合を探す

`python3 scripts/explore.py URL --out DIR` が、スクロール、ページ内リンク、リンクと戻るを Clairn と Chrome に同じ入力で行い、
URL、スクロール、見えている部分、箱の動き、ちらつき(Clairn が入力なしに描き直して箱が動く)を比べる。手順は
`.claude/skills/explore-bugs/SKILL.md`。見つかった不具合は GitHub の Issue で管理する(探す前に `gh issue list` で読み、直したらコミットで閉じる)。`open` のコマンドに `record-frames on` を入れると、ウィンドウが描く絵を順に出す。
