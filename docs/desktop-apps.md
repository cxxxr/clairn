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
| `CLAIRN_UI_DATA` | `store-text` と `user-data-file` の保存先(なければ `$XDG_DATA_HOME/clairn-ui`、それもなければ `~/.local/share/clairn-ui`) |
| `CLAIRN_FRAME_LOG` | フレームごとの時間の内訳を書くファイル |
| `CLAIRN_FILE_DIALOG=builtin` | OS のファイルダイアログの代わりにパスを入力するダイアログ |
| `CLAIRN_MESSAGE_BOX=builtin` | OS のメッセージボックスの代わりにページの中のダイアログ(待てないので、`message-box` はすぐ `cancel` を返す) |
| `CLAIRN_HEAP_MB` | `run` の SBCL のヒープ(既定 4096) |
| `CLYSM_NATIVE_JOBS` | `build` の C のコンパイルの並列数(既定 8) |

## デスクトップとのやりとり

clysm の `ui` のバックエンドの総称関数(`backend-message-box`、`backend-user-data-file`、
`backend-add-recent-document`)を `ui-backend/backend.lisp` が OS のもので実装する。

| 関数 | Clairn での動き |
|---|---|
| `(ui:message-box message &key detail buttons type cancel)` | SDL3 の `SDL_ShowMessageBox`(Linux では zenity、kdialog、X11 の順)。押されたボタンの番号を返すまで待つ。`type` の `"error"`、`"warning"` は SDL の同じ種類に、ほかは情報。題名はウィンドウの題名。Return は最初のボタン、Escape と閉じるは `cancel`。OS のものがなければページの中のダイアログを出して `cancel` を返す(Clairn のバックエンドは `can-wait-p` が偽) |
| `(ui:user-data-file name)` | データのディレクトリ(`store-text` と同じ。上の `CLAIRN_UI_DATA`)のファイル `name` のパス。そのディレクトリ(`name` が `a/b.json` なら `a/` も)を作る |
| `(ui:add-recent-document path)` | `$XDG_DATA_HOME/recently-used.xbel`(なければ `~/.local/share/recently-used.xbel`)に GTK と同じ形で足す(`ui-backend/recent.lisp`)。同じファイルの項目があればその時刻とアプリの回数を更新し、ほかの項目と属性はそのまま残す。XBEL でないファイルには触らない。別のファイルに書いてから置き換える |

SDL 3.4 は、zenity も kdialog もなく X11 のディスプレイも開けない(Wayland だけの)ときに X11 のメッセージボックスに
落ちてプログラムを終えてしまうので、その場合は SDL を呼ばずにページの中のダイアログにする
(`clairn.platform:show-message-box`)。メッセージボックスが出ている間、ウィンドウは描き直されない。

**ウィンドウのクラス**(Wayland の app_id、X11 の WM_CLASS)はプログラムの名前にする
(`clairn-ui/backend:application-id`)。`clairn-ui run` ではシステムの名前(`clairn-ui.sexp` の `:app-id` があればそれ)、
ネイティブ版では実行ファイルの名前(`clairn-ui.sexp` に `:app-id` があればそれ)。`scripts/ui-package` の
`NAME.desktop` の `StartupWMClass=NAME` と合うので、デスクトップがウィンドウをそのアプリとして扱う(アイコン、ドック)。
SDL3 の `SDL_HINT_APP_ID` とアプリのメタデータ(`clairn.platform:set-application-metadata`)をウィンドウを開く前に与え、
X11 では SDL が WM_CLASS のインスタンスを実行ファイルの名前(SBCL なら `sbcl`)にするので、ウィンドウを出したあとに
両方を書き直す(`clairn.platform:set-window-class`)。`recently-used.xbel` のアプリの名前も同じ。

**別のスレッドの処理**の `clairn.platform:background-result` は `(values done-p result error)` を返す。
終わっていなければ `nil`、終わっていれば `t` と関数の値、エラーで終わったときは `t`、`nil` とコンディション。
2 つの値だけを受け取る呼び出しはそのまま動く。

## ファイル

- `bin/clairn-ui`: コマンド
- `ui-backend/`: `ui` のバックエンド(`backend.lisp`)、最近使ったファイル(`recent.lisp`)、ウィンドウとイベントループ(`window.lisp`)、
  開発中の読み込み直し(`dev.lisp`)、プロジェクトの読み書き(`project.lisp`)、テンプレート(`template/`)、例(`examples/`)
- `scripts/ui-sbcl`、`scripts/ui-package`、`scripts/ui-compare`
