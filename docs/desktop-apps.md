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

## 日本語入力(IME)

SDL のウィンドウは IME の変換中の文字(preedit)を自分で描き(SDL のヒント `SDL_IME_IMPLEMENTED_UI` に
`composition`)、候補のウィンドウは IME に任せる。SDL の `SDL_EVENT_TEXT_EDITING` はイベント
`(:text-editing text start length)` になり(`start` から `length` 文字が変換中の文節。-1 はない)、確定した文字は
これまでどおり `(:text string)` で来る。

- `input`、`textarea`、contenteditable では Chrome と同じに、変換中の文字を値や DOM に入れ、下線を付けて描く
  (変換中の文節は太い下線)。ページには compositionstart、compositionupdate、beforeinput と input
  (inputType `insertCompositionText`、isComposing true)、確定で compositionend が出る(`src/script/composition.lisp`)。
  空の preedit と Escape は取り消し(元に戻す)、ほかを押すとそのまま確定する。変換中のキーは IME のもので、ページには行かない。
- フォーカスのある入力欄のキャレットを `SDL_SetTextInputArea` で知らせ、候補がそこに出る。
- ネイティブ要素には `(:text-editing ...)` がそのまま渡る(自分で描く。docs/gui-engine.md 5.6)。
- 確かめ方: `CLAIRN_WINDOW_TEST` の `preedit START LENGTH [STRING]` が `SDL_EVENT_TEXT_EDITING` を合成する。
  Wayland では SDL がコンポジタに入力の位置を送るたびにコンポジタの持つ preedit(合成したものは知らないので空)が
  送り返されて取り消されるので、合成したイベントで確かめるときは `SDL_VIDEO_DRIVER=x11` にする
  (本物の IME では mutter が変換中の文字を送り直す。同じ preedit が続けて来ても何もしない)。

## ファイル

- `bin/clairn-ui`: コマンド
- `ui-backend/`: `ui` のバックエンド(`backend.lisp`)、ウィンドウとイベントループ(`window.lisp`)、
  開発中の読み込み直し(`dev.lisp`)、プロジェクトの読み書き(`project.lisp`)、テンプレート(`template/`)、例(`examples/`)
- `scripts/ui-sbcl`、`scripts/ui-package`、`scripts/ui-compare`
