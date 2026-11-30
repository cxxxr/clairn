# コアエンジンとアプリケーション

Clairn は「ブラウザのコアエンジン」と「アプリケーション」(タブやツールバーのある画面)をディレクトリごと分ける。
コアは Web の仕様の動き(取得、パース、DOM、CSS、レイアウト、描画、JavaScript と Web API、入力の扱い)だけを持ち、
アプリはコアの公開の入口だけを使って、人が操作するブラウザを組み立てる。この文書はその分け方と、移す段階を書く。

## ディレクトリとシステム

| | ディレクトリ | システム | パッケージ |
|---|---|---|---|
| コア | `src/`(今のまま) | `clairn`(と部品の `clairn/core`、`clairn/html` など) | `clairn.browser`、`clairn/encoding` など(`docs/packages.md`) |
| アプリ | `app/`(最上位) | `clairn/app` | `clairn-app/<ファイル>`(`app/tabs.lisp` は `clairn-app/tabs`) |
| コアのテスト | `tests/`(`tests/app/` を除く) | `clairn/tests` ほか | `clairn.test` |
| アプリのテスト | `tests/app/` | `clairn/app-tests` | |

- **コアのディレクトリ(`src/`、`tests/` のコアの部分)からアプリを一切参照しない。** アプリのパッケージ(`clairn-app/`)の名前、
  `app/` のパス、アプリのシステムの名前をコアのファイルに書かない。依存は「アプリ → コア」の一方向だけ。
- コアの部品の名前(`clairn.browser`、`src/browser/` など)は変えない。ほかの担当が部品を移している(`docs/packages.md`)ので、
  ぶつかりを小さくする。`src/browser/` は「1 つの閲覧の文脈」を受け持つコアの部品として残る。
- `app/` は `src/` の package-inferred-system(`clairn`、`:pathname "src/"`)の外にあるので、`clairn.asd` の
  `clairn/app` に `:components` で並べる(`:pathname "app/"`)。パッケージの名前は `docs/packages.md` と同じ考えで
  パスから付け、`app/` を根に `clairn-app/` を頭に付ける(`src/` の推論の名前 `clairn/...` とぶつからない)。
  1 つのファイルが 1 つのパッケージ、`:use` は `:cl` と `:clairn.util` だけ。
- 実行ファイル(`clairn:main`)はアプリまで含めて作る。`scripts/clairn-sbcl`、`scripts/clysm-build`、`scripts/native-build` は
  `clairn/app` を読む。

## コアの公開の入口

コアの単位は **閲覧の文脈**(構造体 `browser`、`src/browser/`)。アプリの 1 つのタブが 1 つの `browser` を持つ。
名前は今の `browser` のまま(関数が多く、ほかの担当が触っているため。改名は分離が終わってから決める)。

`browser` が持つもの(コア):

- ページ(`browser-page`)、セッション履歴(`history`、`index`)、back/forward cache(`cached`)
- 移動: `browser-navigate`、`browser-back`、`browser-forward`、`browser-reload`、`browser-go`
- スクロール(`scroll-x`、`scroll-y`、利用者のなめらかなスクロール)、倍率(`browser-zoom`、`browser-set-zoom`)
- 選択、キャレット、ドラッグ、押されているボタン(`press`)、リンクの上のポインタ(`hover`: アプリはこれを表示する)
- 読み込みの失敗(`error`。ページの場所に出す文言はコアが描く)
- 入力のイベント: `browser-page-event`(下の座標の決まり)。ホイール、マウス、キー、文字、時刻(`:tick`)、大きさ
- 描画: `browser-draw-page`(canvas の **ページの領域**にページ、選択、キャレット、スクロールバー、`<select>` の一覧を描く)
- 画面のない実行: `browser-run-loop`、`browser-wait`、`browser-settle`

座標の決まり: アプリは canvas 全体の大きさ(`width`、`height`)と、ページの領域の上端 `view-top` を `browser` に与える。
ページの領域は canvas の (0, `view-top`) から (`width`, `height`) まで。イベントの座標は canvas の座標のまま渡し、
コアが `view-top` を引く(今の `+toolbar-height+` の役)。

### アプリへ知らせるコールバック(`embedder`)

コアは「タブ」を知らない。ページのスクリプトやリンクがコアの外のことを求めたときは、`browser-embedder` の
構造体 `embedder` のクロージャを呼ぶ。アプリはタブを作るときにこれを与える。与えないと(画面のないコマンド、テスト)
新しい文脈は作られず、`window.open` は `null` を返す。

| クロージャ | 呼ばれるとき | 戻り値 |
|---|---|---|
| `open-fn (browser url &rest keys)` | `window.open`、`target=_blank` や名前の付いた見つからない target のリンク、`link-click-fn` が新しい文脈を選んだクリック。keys: `:name`、`:opener`、`:background`、`:referrer` とフォームの `:method` など | 新しい `browser`、または NIL(開かない) |
| `find-fn (browser name)` | 名前の付いた target(`window.open(url, name)`、`<a target=name>`) | その名前の `browser`、または NIL |
| `focus-fn (browser)` | `window.focus()`、名前で見つけた文脈へ移るとき | — |
| `close-fn (browser)` | `window.close()`(`browser-settle` の中で) | — |
| `download-fn (browser response suggested)` | ページやそのフレームが保存するファイルを受け取った(`suggested` はリンクの `download` 属性)。アプリが保存先を決めて `save-download` で保存する。与えないと保存しない | 保存したパス、または NIL |
| `link-click-fn (browser &key middle ctrl shift alt meta)` | 利用者が中ボタンや修飾キーでリンクをクリックした | NIL(ふつうのクリックとして辿る。中ボタンなら辿らない)、`:background`、`:foreground`(新しい文脈で開く) |
| `url-changed-fn (browser)` | 表示している URL が変わった(移動、履歴、`pushState`) | — |
| `zoom-fn (browser url)` | ページを表示する倍率を決めるとき | サイトの倍率、または NIL |
| `key-fn (browser name ctrl alt shift)` | ページが取らなかったキー | アプリが取ったら真 |
| `contexts-fn (browser)` | 画面なしで回すとき(`browser-run-loop`)に一緒に回す文脈 | `browser` のリスト |

コアの新しい要求(Web の仕様の動き)でアプリの UI が要るときは、このコールバックを足す。コアからアプリの関数を直接呼ばない。

### アプリが持つもの

タブの集まり(`tab-set`)、タブの帯、ツールバー(戻る・進む・再読み込みのボタン、URL の欄、倍率の表示)、
URL の欄の入力(`url-text`、`url-focus`)、ステータスの表示、ブラウザのショートカット(Ctrl+T/W/Tab/L/Q、Ctrl+±/0、Alt+←/→、
F5)、修飾キーや中ボタンのクリックをどう開くか(`link-click-fn`)、ダウンロードの保存先(`app/downloads.lisp`:
`$CLAIRN_DOWNLOADS`、`~/Downloads`)と一覧、プロファイルの場所と保存する時(`app/profile.lisp`。下)、
サイトごとの倍率の保存(`*host-zooms*`)、ウィンドウのイベントループ
(`run-browser`: `clairn.platform:run-window` にイベントを渡し、ツールバーとページを描く)、`open` コマンドの台本の実行
(`run-browser-script`。タブの操作 `print-tabs`、`switch-tab` を含む)。

アプリはイベントを受け、ツールバーの領域(`y < view-top`)のものとショートカットを自分で処理し、残りを表示中のタブの
`browser` へ `browser-page-event` で渡す。描くときはツールバーを描き、`browser-draw-page` でページの領域を描かせる。

### プロファイル

cookie と localStorage の保存の仕組みはコアの `clairn.net`(`src/net/profile.lisp`)にある。部品ごとに記録のファイルを持ち
(`register-profile-part`、`read-records`、`write-records`)、`save-profile` が変わった部品を `*profile-directory*` に書く。
コアは環境変数を読まず、`*profile-directory*` の既定は NIL(保存しない)。

どこに、いつ保存するかはアプリの `app/profile.lisp` が決める。コマンドは `clairn:*call-command*`(`src/main.lisp` の
`run-command` がコマンドをこれに包んで呼ぶ)を `call-with-profile` にして、`$CLAIRN_PROFILE` を使い、コマンドが終わったら保存する。
ウィンドウ(`run-browser`)は `$CLAIRN_PROFILE` がなければ `$XDG_DATA_HOME/clairn/`(`~/.local/share/clairn/`)を使い、
数秒ごとと閉じるときに保存する。

## 画面のないコマンド

`fetch`、`dump-dom`、`dump-dom-js`、`style`、`rects`、`boxes`、`screenshot`、`eval`、`time` はコアの入口だけで動くので、
コアのツールとして `src/main.lisp` に残す。`src/main.lisp` はコマンドの表(`define-command`)と `main` を持つ。
`open`(ウィンドウ、または台本でアプリを操作する)はアプリの `app/commands.lisp` が同じ表に足す。

## 依存の向きを機械で守る

`scripts/lint` に次の検査を足す(段階 (d))。

- `src/`、`tests/`(`tests/app/` を除く)の `.lisp` に `clairn-app/`、`clairn/app` が現れない。
- `clairn.asd` のコアのシステム(`clairn/app` と `clairn/app-tests` 以外)の `:depends-on` に `clairn/app` がない。

## 移す段階

各段階でテスト(`scripts/test-sbcl` 全体、`scripts/test-clysm`、`scripts/lint`、`scripts/check-layout-tests`、
`scripts/clysm-build`、`scripts/check-m7`)を通して push する。関数の中身はできるだけ変えず、関数ごとファイルを移す。

- **(a) 境界の型と入口**: `src/browser/embedder.lisp` に `embedder` を作り、`browser` に `embedder` と `view-top` を足す。
  コアの中でタブの関数を直接呼んでいたところ(`tab-context` の `window.open`、リンクの target、`window.close`、ダウンロード、
  URL の欄の更新)と `+toolbar-height+` を、それぞれ `embedder` と `view-top` を通す形にする。今のタブの実装が
  既定の `embedder` を与えるので、動きは変わらない。
- **(b) アプリを移す**: `tab-set`、タブの帯、ツールバー、URL の欄、ショートカット、倍率の保存、ダウンロードの一覧、
  `run-browser`、`run-browser-script` を `app/` へ移す。`browser` から `url-text`、`url-focus`、`status`、`downloads`、
  `tabs`、`opener-tab` を外し、アプリの `tab` の構造体へ移す。`browser-event` を「アプリの処理 + `browser-page-event`」に、
  `browser-draw` を「ツールバー + `browser-draw-page`」に分ける。`open` コマンドと実行ファイルのスクリプトを `clairn/app` に切り替える。
- **(c) テストを分ける**: `tests/browser/window.lisp` のうち、タブ、ツールバー、URL の欄、ショートカット、`open` の台本の
  テストを `tests/app/` へ移す(期待値は変えない)。
- **(d) 守る**: `scripts/lint` に上の検査を入れ、`CLAUDE.md` の「システムの構成」に分け方を書く。

## 進み具合

- [x] 設計(この文書)
- [x] (a) 境界の型と入口(`src/browser/embedder.lisp`)。
- [x] (b) アプリを `app/` へ移す(`zoom.lisp`、`tabs.lisp`、`toolbar.lisp`、`window.lisp`、`script.lisp`、`commands.lisp`)。
  コアの `browser-run-loop` は `related-contexts`(embedder の `contexts-fn`)で関わる文脈を回し、`tab-list` を見ない。
  `*default-embedder*` の既定は NIL、`view-top` の既定は 0(アプリの `make-tab-in` が `+toolbar-height+` を渡す)。
  embedder に `zoom-fn`(Ctrl+ホイールなどの倍率の変更)、`key-fn`(ページが取らなかったキー)、`contexts-fn` を足した。
  コアの入口に `browser-script-command`(`open` の台本の 1 行。`:event-fn` と `:draw-fn` でアプリの処理を通す)、
  `browser-pending-p`、`browser-run-ready`、`browser-navigate-soon`、`browser-name`、`browser-closed-p`、
  `browser-can-go-p`、`browser-dragging-p`、`browser-cancel-press`、`browser-record-frames` を足した。
  コアには 1 つの文脈だけの便利な形(`browser-event` = `browser-page-event` + 落ち着くまで回す、`browser-draw`)を残す。
  タブ、倍率、ダウンロード、`open` の台本のテストは (b) で `tests/app/window.lisp`(`clairn/app-tests`)へ移した。
  `scripts/test-sbcl` と `scripts/test-clysm` の既定は `clairn/app-tests`(コアのテストも含む)。
- [x] (c) テストを分ける。(b) のあとの `tests/` を調べ、タブ、ツールバー、URL の欄、ショートカット、倍率の保存、
  ダウンロードの一覧を前提にするテストは `tests/app/` のほかに残っていない(`scripts/test-sbcl clairn/tests` はアプリを読まずに通る)。
- [x] (d) `scripts/lint` に依存の向きの検査を入れた(わざと `src/`、`tests/`、`clairn.asd` に参照を入れて落ちるのを確かめた)。
  `CLAUDE.md` の「動かし方」と「システムの構成」に分け方を書いた。あわせて、コアに残っていたブラウザのショートカット
  (Backspace と Shift+Backspace、マウスの「戻る」「進む」ボタン)をアプリへ移し(`app/tabs.lisp` の `key-fn`、
  `app/window.lisp` の `tab-event`)、`src/browser/bench.lisp` が (b) で消えた `active-tab` を呼んでいたのを直した。

- [x] (e) 残り(分離の完了)。`src/browser/` に残っていたアプリ寄りのものを移した。
  - ダウンロードの保存先: `downloads-directory` と `*downloads-directory*` を `app/downloads.lisp` へ。コアの `download-fn` は
    保存するファイル(応答と `download` 属性)をアプリに渡し、`save-download` は保存先のディレクトリを引数に取る。
    embedder のない文脈(画面のないコマンド)は保存しない(`window.open` が `null` を返すのと同じ)。
  - プロファイル: 上の「プロファイル」。`default-profile-directory` と `$CLAIRN_PROFILE` を読むところを `app/profile.lisp` へ。
  - Ctrl/中ボタンのクリック: どの修飾キーで裏・表の新しい文脈に開くかを embedder の `link-click-fn`(アプリの
    `link-click-tab`)へ。コアはクリックのボタンと修飾キーを渡すだけ(スクリプトの側は `browsing-context` の `link-click-fn`)。
    `other-buttons-and-modifier-keys` のうち Ctrl のクリックで辿らないことの確かめは `tests/app/window.lisp` へ移した。
  - `zoom-key-p` は `ctrl-only-key-p` にした(Ctrl と一緒のときだけキーとして渡す、文字を打つキー)。プラットフォームのキーの
    変換としてコアに残し、倍率への割り当てはアプリの `zoom-key-command` だけが持つ。
  - `tab-run-loop` を `context-run-loop` に、`clairn.script` の `open-in-new-tab` と `:user-new-tab` を
    `open-in-new-context` と `:user-new-context` にし、コアのコメントの「tab」を閲覧の文脈の言葉に直した
    (残る `tab` は Tab キーと `tabindex` のもの)。

コアとアプリの分離はこれで完了した。コアのディレクトリにタブ、ツールバー、ショートカット、ダウンロードの保存先、
プロファイルの場所の決めごとは残っていない。新しいアプリの機能は人の指示があるときだけ `app/` に足す。
