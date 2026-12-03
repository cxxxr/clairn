# デスクトップアプリケーションを作る

clysm の GUI フレームワーク `ui` で書いたプログラムを、Clairn のエンジンで描く 1 つの実行ファイルにできる
(実行時にブラウザも Electron も Node.js も要らない)。開発中は同じプログラムを SBCL の上で動かし、
保存したコードとスタイルシートを動いているウィンドウに反映する。

使い方の説明は clysm のマニュアルの
[18 章 ネイティブのデスクトップアプリケーション(Clairn)](https://github.com/cxxxr/clysm/blob/main/docs/ui/guide/18-native.md)
にある(`ui` そのものは同じマニュアルのほかの章)。設計と測った数字は [gui-engine.md](gui-engine.md)。

## コマンド

`bin/clairn-ui`(PATH の通ったディレクトリからリンクしてよい)。

| コマンド | すること |
|---|---|
| `clairn-ui new NAME [DIR]` | プロジェクト(`NAME.asd`、`src/`、`css/`、`clairn-ui.sexp`)を作る |
| `clairn-ui run [--watch] [--swank PORT] [--width W --height H --title T]` | SBCL で動かす。`--watch` は Lisp のファイルを保存したら読み込み直す。スタイルシートはいつも読み込み直す |
| `clairn-ui eval [--port PORT] FORM` | `run --swank` で動いているプログラムで式を評価する(既定のポートは 4005) |
| `clairn-ui build [-o OUT] [-O LEVEL]` | ネイティブの実行ファイルを作る(既定は `build/NAME`。数分と数 GB のメモリがかかる。`-O 1` で C のコンパイルが半分ほど) |
| `clairn-ui package PROGRAM OUT-DIR --name NAME ...` | 配る形(AppDir、`install.sh`、tar.gz、`--appimage`)にする(`scripts/ui-package`) |

`run` と `build` は `-C DIR` で別のディレクトリのプロジェクトを、`--system NAME` で `.asd` が複数あるときのシステムを選べる。
clysm は `$CLYSM`(ディレクトリか `bin/clysm`)、なければ `~/src/clysm`。

## 環境変数

| 変数 | 意味 |
|---|---|
| `CLAIRN_UI_CSS` | アプリのあとに読むスタイルシート(`:` 区切り)。保存すると読み込み直す |
| `CLAIRN_UI_RESOURCES` | リソースのディレクトリ(なければ実行ファイルの `../share/NAME/`) |
| `CLAIRN_UI_DATA` | `store-text` の保存先(なければ `$XDG_DATA_HOME/clairn-ui`) |
| `CLAIRN_FRAME_LOG` | フレームごとの時間の内訳を書くファイル |
| `CLAIRN_FILE_DIALOG=builtin` | OS のファイルダイアログの代わりにパスを入力するダイアログ |
| `CLAIRN_HEAP_MB` | `run` の SBCL のヒープ(既定 4096) |
| `CLYSM_NATIVE_JOBS` | `build` の C のコンパイルの並列数(既定 8) |

## ドラッグ&ドロップ

Electron と同じように、ブラウザのドラッグ&ドロップ(HTML の仕様と Chrome の動き)がそのまま使える。

- 要素のドラッグ: `draggable="true"` の要素、リンク、画像は、押して 4 ピクセル動かすと `dragstart` を受け、
  動かすあいだ `drag`、`dragenter`、`dragover`、`dragleave` を受ける。`dragover` を取り消した要素の上で離すと
  そこが `drop` を受け、最後にドラッグした要素が `dragend` を受ける。`dataTransfer` の `setData`、`getData`、`types`、`effectAllowed`、`dropEffect`、`setDragImage` が使える。
  ポインタには、ドラッグしている要素の半透明の絵が付いてくる。ほかのアプリケーションへは持ち出せない。
- `ui` のプレゼンテーション(`define-drag-and-drop-translator`)はこれで動く(`begin-drag` は `dataTransfer` に文字列を入れる)。
- ほかのアプリケーション(ファイルマネージャなど)からのファイルと文字列: ウィンドウは SDL の DROP のイベントを
  `(:drag-files-over x y)`、`(:drop-files x y paths)`、`(:drop-text x y text)`、`(:drag-files-leave)` にし、
  ページには Chrome と同じく `dragenter`、`dragover`、`dragleave`、`drop` が届く(`dataTransfer.files` に `File`、
  `types` に `Files`。ファイルの中身は落としたときにだけわかる)。ファイルの入力欄に落とせば選んだことになり、
  テキストの欄に文字列を落とせば入る。`ui` のペインは `:drop-callback`(ペインと、落としたファイルのパスのリストを受ける関数)で受け取れる。
  何も受け取らない場所に落としても、Clairn のブラウザと違ってファイルを開かない(アプリの文書はそのまま)。
- 確かめ: `CLAIRN_WINDOW_TEST` の手順 `drag-file X Y`、`drop-file X Y PATH...`、`drop-text X Y TEXT`、`drag-leave`
  (`src/platform/sbcl-window.lisp`)、`open` のコマンド `drag-files`、`drop-files`、`drop-text`、`drag-leave`、
  テストは `tests/ui-backend/drag.lisp`。

## ファイル

- `bin/clairn-ui`: コマンド
- `ui-backend/`: `ui` のバックエンド(`backend.lisp`)、ウィンドウとイベントループ(`window.lisp`)、
  開発中の読み込み直し(`dev.lisp`)、プロジェクトの読み書き(`project.lisp`)、テンプレート(`template/`)、例(`examples/`)
- `scripts/ui-sbcl`、`scripts/ui-package`、`scripts/ui-compare`
