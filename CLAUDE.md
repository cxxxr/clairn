# Clairn

Common Lisp でフルスクラッチ実装する Web ブラウザ。ゴールと前提は `docs/tech-stack.md`。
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
- 1 つのファイルが 1 つのパッケージを定義する(決まりは `docs/packages.md`)。
- 依存ライブラリは増やさない。
- コードの規約は `contract.yml`。`scripts/review`(Code Contractor の `contractor-cli validate --ai`)で変更を確かめる。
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
