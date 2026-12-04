# Clairn

Common Lisp でフルスクラッチ実装する Web ブラウザ。ゴールと前提は `docs/tech-stack.md`、設計は `docs/architecture.md`。
コアを GUI アプリの描画エンジンとしても使う仕組みが **Stele**(`docs/gui-engine.md`、`docs/desktop-apps.md`、GUI フレームワーク `stele/ui/` のマニュアルは `docs/stele/`)。

## 動かし方

テストはリポジトリのルートで実行する。

```sh
scripts/test-sbcl                 # テスト(SBCL)。部品だけなら scripts/test-sbcl clairn/html-tests のようにシステムを渡す
scripts/test-clysm                # テスト(clysm)
scripts/test-native               # テスト(clysm のネイティブ版)
scripts/test-stele-ui             # Stele の GUI フレームワークのテスト
scripts/clairn-sbcl fetch URL     # コマンドを SBCL で実行(clysm は scripts/clysm-build && scripts/clairn-clysm)
scripts/native-build && scripts/clairn-native open URL  # ネイティブ版
```

## 決まり

- **clysm と SBCL の両方で動くこと。** 中核のコードは ANSI Common Lisp だけで書く。処理系やホストに依存するものは `src/platform/` に置く。
- clysm の fixnum は 31 ビット。ビット演算や乗算で 2^29 を超えうる値を fixnum と宣言しない。
- 文字の大小変換は ASCII だけを対象にする(`ascii-downcase` など)。`string-equal` や `char-downcase` を HTML/CSS の名前に使わない。
- 深い再帰を避ける。DOM の走査はループで書く(`do-descendants`)。Wasm のスタックは浅い。
- 入力は `(unsigned-byte 8)` のベクタで受け、`clairn.encoding` でデコードする。ストリームの external-format に頼らない。
- 1 つのファイルが 1 つのパッケージを定義する(決まりは `docs/packages.md`)。
- 依存ライブラリは増やさない。
- テストは `clairn.test`(`deftest`、`is`、`is-equal`)で書き、`clairn.asd` の `clairn/tests`(アプリは `clairn/app-tests`)の `:depends-on` に加える。
- CL のシンボルと同じ名前でテストやローカル関数を作らない(`labels`、`phase` など)。
- `clairn.util` が export している名前(`index`、`concat`、`while` など)を別のファイルで定義しない(上書きになる)。必要なら `:shadow` する。
- コミットの前に `scripts/test-sbcl` と `scripts/lint` を通す。区切りごとに main にコミットして push する。コミットメッセージは日本語。

## コアとアプリ

- コア `src/`(テスト `tests/`)は Web の仕様の動きだけを持つ。アプリ `app/`(テスト `tests/app/`)はタブ、ツールバー、ウィンドウのイベントループ、`open` コマンドなど。
- 依存は「アプリ → コア」の一方向だけ。コアがコアの外のことを求めるときは `src/browser/embedder.lisp` のクロージャを通す。`scripts/lint` が検査する。
- アプリの機能は人間の指示なしに足さない。

## スクリプティング

- `src/script/prelude.js` を変えたら `scripts/gen-script-prelude` で作り直す。
- JS エンジン(`src/js/`)に頼みたいことは `docs/js-engine-requests.md` に書く。

## Chrome との比較

レイアウトを変えたら Chrome と比べる。小さい再現は `tests/layout/` に置く。

```sh
scripts/layout-diff FILE-OR-URL [-v] [--js] [--relative]   # 全要素の矩形を Chrome と比べる
scripts/check-layout-tests                                 # tests/layout/ の全ページ
node scripts/chrome-ref.mjs eval URL 'JS の式'              # Chrome 側の値を調べる
```

操作したときの不具合は `explore-bugs` のスキルで探し、GitHub の Issue で管理する(直したらコミットで閉じる)。
