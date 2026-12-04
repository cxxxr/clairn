# Stele: デスクトップアプリケーションを作る

**Stele**(ステレ。石碑)は、Common Lisp でデスクトップアプリケーションを作る仕組み。アプリは Stele の
GUI フレームワーク(`stele/ui/`、パッケージ `stele/ui`。CAPI と CLIM に倣ったもの。もとは clysm の `ui`)で書き、
Clairn のエンジンが描く。配るのは 1 つの実行ファイルで(Electron の Chromium と Node.js の代わりに、Clairn と
clysm のネイティブ版を使う)、実行時にブラウザも Electron も Node.js も要らない。開発中は同じプログラムを SBCL の
上で動かし、保存したコードとスタイルシートを動いているウィンドウに反映する。clysm が要るのは実行ファイルを作る
`stele build` だけ。

| もの | 名前 |
|---|---|
| フレームワーク | ASDF のシステム `stele`(`stele.asd`、`stele/ui/`)、パッケージ `stele/ui`。ほかに `stele/editor`(エディタの部品)、ブラウザと Electron のバックエンド `stele/dom`、`stele/desktop` |
| Clairn が描くバックエンド | システム `clairn/stele`(`stele/*.lisp`)、パッケージ `stele/window`、`stele/backend` など |
| コマンド、設定、環境変数、データ | `bin/stele`、`stele.sexp`、`STELE_*`、`~/.local/share/stele/` |

使い方の説明は [Stele のマニュアル](stele/README.md)。ネイティブのアプリは
[18 章 ネイティブのデスクトップアプリケーション](stele/guide/18-native.md)。何もないマシンで使えるようにする手順は
[stele-setup.md](stele-setup.md)。設計と測った数字は [gui-engine.md](gui-engine.md)。

## まず見る例

`stele/examples/album.lisp`(200 行ほど)は、写真をドロップすると並ぶアルバム。ファイルマネージャからのドロップ、
OS のメニュー、日本語の入力、別の OS ウィンドウ(説明を変えるとそちらもすぐ変わる)、OS のダイアログを 1 つずつ使っている。

```sh
scripts/ui-sbcl "アルバム" stele/examples/album.css stele/examples/album.lisp
scripts/ui-build build/album "アルバム" stele/examples/album.css stele/examples/album.lisp
build/album
```

## コマンド

`bin/stele`(PATH の通ったディレクトリからリンクしてよい)。

| コマンド | すること |
|---|---|
| `stele new NAME [DIR]` | プロジェクト(`NAME.asd`、`src/`、`css/`、`stele.sexp`、`asdf.conf`)を作る。`asdf.conf` はこのマシンの Clairn(`stele.asd`)の場所で(git に入れない。`run` と `build` はなければ作る)、`.asd` は ASDF が `stele` を知らないときにそれを読む。SLIME、Lem、素の SBCL からもシステムを読める |
| `stele run [--watch] [--swank PORT] [--width W --height H --title T]` | SBCL で動かす。`--watch` は Lisp のファイルを保存したら読み込み直す。スタイルシートはいつも読み込み直す |
| `stele eval [--port PORT] FORM` | `run --swank` で動いているプログラムで式を評価する(既定のポートは 4005) |
| `stele build [-o OUT] [-O LEVEL]` | ネイティブの実行ファイルを作る(既定は `build/NAME`。数 GB のメモリがかかる。初めては数分、`-O 1` で C のコンパイルが半分ほど。Linux では clysm がコンパイルした C をキャッシュに残し(`~/.cache/clysm/native`、`CLYSM_NATIVE_CACHE`)、アプリを少し変えたあとは 1 分ほど) |
| `stele package PROGRAM OUT-DIR --name NAME ...` | 配る形(AppDir、`install.sh`、tar.gz、`--appimage`)にする(`scripts/ui-package`) |

REPL(SLIME、Lem、素の SBCL)からは、`(asdf:load-system "stele/dev")` のあと `(stele/dev:run "NAME")`
(システムの名前かプロジェクトのディレクトリ)でウィンドウが開く。ウィンドウは Lisp のメインスレッドで動き
(GNOME の Wayland のタイトルバーも macOS のウィンドウもメインスレッドだけ)、SLIME や Lem の REPL からは
すぐに戻る。端末の REPL からは閉じるまで戻らない。

`run` と `build` は `-C DIR` で別のディレクトリのプロジェクトを、`--system NAME` で `.asd` が複数あるときのシステムを選べる。
プロジェクトのディレクトリの `.asd` は、ASDF の探す場所(`~/common-lisp/` など)にある同じ名前のシステムより先に使う
(git の worktree で作業しても、そのディレクトリのコードが動く。`run` は ASDF の検索関数で、`build` は `CL_SOURCE_REGISTRY` の先頭にディレクトリを置いて)。
`.asd` は `:class :package-inferred-system` でもよい(`stele.asd` がパッケージ `stele/ui` をシステム `stele` のものとして登録している)。
`run --watch` はプロジェクトのシステムが依存する `NAME/...` のシステムのファイルも監視する。
clysm(`build` だけが使う)は `$CLYSM`(ディレクトリか `bin/clysm`)、なければ `~/src/clysm`。

## 複数のウィンドウ

`(stele/ui:display interface :window :system)` は、インターフェースを OS の別のウィンドウに出す。大きさは
`:best-width`、`:best-height`(なければ `:width`、`:height`)、題はインターフェースの題、最小の大きさとアイコンも
インターフェースのもの。状態はプログラムに 1 つで、片方のウィンドウで変えたものはもう片方にもすぐ出る。
そのウィンドウで開いたダイアログやメニューはそのウィンドウに出る。閉じるボタンは `stele/ui:quit-interface`
(`:confirm-destroy-function` が偽を返せば閉じない)、`stele/ui:raise-interface` は前に出す。主のウィンドウを閉じると
(確かめの関数を通って)アプリが終わり、ほかのウィンドウも閉じる。ブラウザと Electron では `:window t`
(ページの中の窓)と同じになる。

例: `stele/examples/windows.lisp`(設定を別のウィンドウで開き、両方で同じ名前と数を変える)。

```sh
scripts/ui-sbcl "Windows" stele/examples/windows.css stele/examples/windows.lisp
scripts/ui-build build/windows "Windows" stele/examples/windows.css stele/examples/windows.lisp
```

設計は [gui-engine.md](gui-engine.md) の 5.10。

## メニュー

`(stele/ui:install-commands stele/ui:*backend*)` で、主のウィンドウの上端にメニューバーが付く(GNOME の GTK のアプリと同じ形)。
並ぶのはインターフェースの `:menu-bar`(`:commands` やコマンドの `:menu`)のメニューで、最初のメニューの最後に Quit
(Ctrl+Q)、続いて標準の Edit(元に戻す、やり直す、切り取り、コピー、貼り付け、削除、すべて選択。ページの中のキーとして
送る)と View(Ctrl+0、Ctrl++、Ctrl+-、F11)が付く。名前は `install-commands` の `:edit-label`、`:view-label`、`:quit-label`。
インターフェースは自分のメニューバーをページに描かなくなる(`stele/ui:native-menus-p` が真)。

- 開いたメニューは OS のポップアップのウィンドウ(`SDL_CreatePopupWindow`。Wayland の xdg_popup、X11 の
  オーバーライドリダイレクトのウィンドウ)に、Clairn が描く小さな文書として出る。項目、キーの表示(Ctrl+N)、
  無効、チェックマーク、区切り、メニューの中のメニュー(もう 1 つのポップアップ)。開いている間も状態に追従する。
- マウス: 見出しを押すと開き、開いている間は見出しの上を動かすと切り替わる。押したまま項目まで動かして離しても選べる。
  外を押すと閉じる(その押下はページに渡さない)。キーボード: F10 で最初のメニュー、Alt だけを押して離すと見出しの
  選択、Alt と下線の文字(`&File` の F)でそのメニュー、矢印、Home、End、Enter、Space、Escape、項目の下線の文字。
- 項目の関数は主のウィンドウのバックエンドで `stele/ui:with-error-dialog` の中で呼ばれる。
- 右クリックのメニュー(`stele/ui:popup-menu`、`:pane-menu`、プレゼンテーションのメニュー)も同じポップアップに出る。
- 見た目はアプリの `--ui-*` の CSS 変数に従う(ポップアップの文書に主のウィンドウの計算した値を写す)。
  `.ui-native-menu-bar`、`.ui-native-menu` をアプリのスタイルシートで変えられる。
- ポップアップを作れないとき(ウィンドウのないテスト、作るのに失敗したとき、`STELE_MENUS=page`)は、
  同じメニューをウィンドウのページの中に重ねて描く。

例: `stele/examples/menus.lisp`(メモの一覧。メニューの中のメニュー、状態に追従する無効とチェック、右クリックのメニュー)。

```sh
scripts/ui-sbcl "Menus" stele/examples/menus.css stele/examples/menus.lisp
scripts/ui-build build/menus "Menus" stele/examples/menus.css stele/examples/menus.lisp
```

設計は [gui-engine.md](gui-engine.md) の 5.11。

## 環境変数

| 変数 | 意味 |
|---|---|
| `STELE_CSS` | アプリのあとに読むスタイルシート(`:` 区切り)。保存すると読み込み直す |
| `STELE_RESOURCES` | リソースのディレクトリ(なければ実行ファイルの `../share/NAME/`) |
| `STELE_DATA` | `store-text` と `user-data-file` の保存先(なければ `$XDG_DATA_HOME/stele`、それもなければ `~/.local/share/stele`) |
| `CLAIRN_FRAME_LOG` | フレームごとの時間の内訳を書くファイル |
| `CLAIRN_FILE_DIALOG=builtin` | OS のファイルダイアログの代わりにパスを入力するダイアログ |
| `CLAIRN_MESSAGE_BOX=builtin` | OS のメッセージボックスの代わりにページの中のダイアログ(待てないので、`message-box` はすぐ `cancel` を返す) |
| `STELE_MENUS=page` | メニューを OS のポップアップのウィンドウでなく、ウィンドウのページの中に出す |
| `CLAIRN_HEAP_MB` | `run` の SBCL のヒープ(既定 4096) |
| `CLAIRN_WINDOW_TEST` | ウィンドウに本物の SDL のイベントとして送る手順(`;` 区切り。`click X Y`、`key NAME`、`keyup NAME`、`text S`、`drop-file X Y PATH...`、`drop-text X Y TEXT`、`drag-file X Y`、`drag-leave`、`shot FILE`、`close`、`window N` で N 番目のウィンドウへ、`windows` で開いているウィンドウの題(ポップアップは大きさと親からの位置)を出す。`key` の名前は `f10`、`f11`、`alt` なども。`src/platform/sbcl-window.lisp`) |
| `CLYSM_NATIVE_JOBS` | `build` の C のコンパイルの並列数(既定 8) |
| `CLYSM_NATIVE_CACHE` | `build` が C のオブジェクトファイルを残すキャッシュ(既定 `~/.cache/clysm/native`。`off` で使わない。14 日使われなかったものは消える) |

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

## デスクトップとのやりとり

Stele のフレームワークのバックエンドの総称関数(`backend-message-box`、`backend-user-data-file`、
`backend-add-recent-document`)を `stele/backend.lisp` が OS のもので実装する。

| 関数 | Clairn での動き |
|---|---|
| `(stele/ui:message-box message &key detail buttons type cancel)` | SDL3 の `SDL_ShowMessageBox`(Linux では zenity、kdialog、X11 の順)。押されたボタンの番号を返すまで待つ。`type` の `"error"`、`"warning"` は SDL の同じ種類に、ほかは情報。題名はウィンドウの題名。Return は最初のボタン、Escape と閉じるは `cancel`。OS のものがなければページの中のダイアログを出して `cancel` を返す(Clairn のバックエンドは `can-wait-p` が偽) |
| `(stele/ui:user-data-file name)` | データのディレクトリ(`store-text` と同じ。上の `STELE_DATA`)のファイル `name` のパス。そのディレクトリ(`name` が `a/b.json` なら `a/` も)を作る |
| `(stele/ui:add-recent-document path)` | `$XDG_DATA_HOME/recently-used.xbel`(なければ `~/.local/share/recently-used.xbel`)に GTK と同じ形で足す(`stele/recent.lisp`)。同じファイルの項目があればその時刻とアプリの回数を更新し、ほかの項目と属性はそのまま残す。XBEL でないファイルには触らない。別のファイルに書いてから置き換える |

SDL 3.4 は、zenity も kdialog もなく X11 のディスプレイも開けない(Wayland だけの)ときに X11 のメッセージボックスに
落ちてプログラムを終えてしまうので、その場合は SDL を呼ばずにページの中のダイアログにする
(`clairn.platform:show-message-box`)。メッセージボックスが出ている間、ウィンドウは描き直されない。

**ウィンドウのクラス**(Wayland の app_id、X11 の WM_CLASS)はプログラムの名前にする
(`stele/backend:application-id`)。`stele run` ではシステムの名前(`stele.sexp` の `:app-id` があればそれ)、
ネイティブ版では実行ファイルの名前(`stele.sexp` に `:app-id` があればそれ)。`scripts/ui-package` の
`NAME.desktop` の `StartupWMClass=NAME` と合うので、デスクトップがウィンドウをそのアプリとして扱う(アイコン、ドック)。
SDL3 の `SDL_HINT_APP_ID` とアプリのメタデータ(`clairn.platform:set-application-metadata`)をウィンドウを開く前に与え、
X11 では SDL が WM_CLASS のインスタンスを実行ファイルの名前(SBCL なら `sbcl`)にするので、ウィンドウを出したあとに
両方を書き直す(`clairn.platform:set-window-class`)。`recently-used.xbel` のアプリの名前も同じ。

**別のスレッドの処理**の `clairn.platform:background-result` は `(values done-p result error)` を返す。
終わっていなければ `nil`、終わっていれば `t` と関数の値、エラーで終わったときは `t`、`nil` とコンディション。
2 つの値だけを受け取る呼び出しはそのまま動く。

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
  テストは `tests/stele/drag.lisp`。

## ファイル

- `bin/stele`: コマンド
- `stele/`: `ui` のバックエンド(`backend.lisp`)、最近使ったファイル(`recent.lisp`)、ウィンドウとイベントループ(`window.lisp`)、
  開発中の読み込み直し(`dev.lisp`)、プロジェクトの読み書き(`project.lisp`)、テンプレート(`template/`)、例(`examples/`)
- `scripts/ui-sbcl`、`scripts/ui-build`、`scripts/ui-package`、`scripts/ui-compare`
- テスト: `tests/stele/`(`scripts/test-native clairn/stele-tests`、SBCL では
  `scripts/ui-sbcl --main '(progn (asdf:load-system "clairn/stele-tests") (clairn.test:run-tests-and-exit))' '' ''`)
