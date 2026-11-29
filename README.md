# Clairn

Common Lisp でフルスクラッチ実装する Web ブラウザ。ゴールと前提は [docs/tech-stack.md](docs/tech-stack.md) にある。

URL、HTTP、文字コード、HTML のパース、CSS、DOM、スタイル計算、レイアウト、ペイント、JavaScript エンジンは、このリポジトリの Common Lisp のコードである。同じコードが **clysm**(Common Lisp → WebAssembly GC)と **SBCL** の両方で動く。TLS、ウィンドウと入力、フォントのラスタライズとシェーピング、解凍、画像のデコードだけは既存の実装を使う。

| | clysm | SBCL |
|---|---|---|
| TLS とソケット | Node.js の `node:tls` / `node:net` | OpenSSL(cl+ssl)、sb-bsd-sockets |
| ウィンドウと入力 | Electron のウィンドウ(`<canvas>` を1つ置くだけ) | SDL2 |
| フォント | Canvas 2D(`measureText`、`fillText`) | fontconfig、FreeType、HarfBuzz |
| 描画 | Canvas 2D | 自前のソフトウェアラスタライザ |
| 画像のデコード | `createImageBitmap` | SDL2_image |
| 解凍 | chipz | chipz |

## 動かす

必要なもの: SBCL と Quicklisp、Node.js 24、clysm のチェックアウト(`~/src/clysm`、または環境変数 `CLYSM` に `bin/clysm` のパス)。SBCL 側は共有ライブラリ libssl、libSDL2、libSDL2_image、libfreetype、libharfbuzz、libz と `fc-match` を使う。clysm 側は初回に `electron/` で Electron を npm からインストールする。

```sh
# ウィンドウを開く
scripts/clairn-sbcl open https://ja.wikipedia.org/wiki/Common_Lisp
scripts/clysm-build && scripts/clairn-clysm open https://ja.wikipedia.org/wiki/Common_Lisp
```

ウィンドウでは、リンクのクリック、ホイールや矢印キーでのスクロール、戻る(Alt+←、Backspace、ツールバーの ◀)、進む(Alt+→)、再読み込み(F5)、URL の入力(Ctrl+L)ができる。

ページのスクリプトは自前の JavaScript エンジンで実行する。`--nojs` を付けると実行しない。

ウィンドウなしのコマンド(`scripts/clairn-sbcl` と `scripts/clairn-clysm` で同じ):

| コマンド | 内容 |
|---|---|
| `fetch URL` | 取得してデコードした HTML |
| `dump-dom URL` | DOM ツリー(html5lib-tests の形式) |
| `style URL` | 要素ごとの計算済みスタイル(JSON Lines) |
| `rects URL [幅 高さ]` | 要素ごとのボーダーボックス(JSON Lines) |
| `boxes URL` | レイアウト後のボックスツリー |
| `shown URL` | 表示されるテキスト、画像、リンク |
| `screenshot URL FILE.png [幅 高さ [full]]` | PNG に描画 |
| `time URL` | 取得から描画までの各段階の時間 |
| `eval URL 式` | ページを読み込んでから JavaScript の式を評価する |
| `open URL コマンド...` | ウィンドウなしでブラウザを操作する(`click X Y`、`click-on セレクタ`、`type 文字列`、`key Enter`、`scroll DY`、`back`、`forward`、`eval 式`、`screenshot FILE`、`print-url` など) |

## 確かめる

```sh
scripts/test-sbcl            # テスト(SBCL)。部品だけなら scripts/test-sbcl clairn/html-tests など
scripts/test-clysm           # テスト(clysm)
```

マイルストーン(docs/tech-stack.md の 3.1 節)ごとの確認。Chrome(`google-chrome`)を基準にする。どれも clysm と SBCL の両方で実行する。

| | スクリプト | 内容 |
|---|---|---|
| M1 取得 | `scripts/clairn-* fetch URL` | 4ページの HTML が curl の結果と一致する |
| M2 パース | `scripts/test-* clairn/html-tests`、`dump-dom` | html5lib-tests のトークナイザ 7032 件と tree construction 1784 件 |
| M3 スタイル | `scripts/check-m3` | 計算済みスタイルを Chrome の `getComputedStyle` と比べる |
| M4 表示 | `scripts/check-m4`、`scripts/check-window` | テキスト、画像、リンクがすべて表示され、重なりや隠れがないことを Chrome と比べる。ウィンドウは実際の入力イベントで操作する |
| M5 閲覧 | `scripts/check-m5`、`scripts/check-window` | リンクの遷移、スクロール、戻る、進む |
| M6 レイアウト | `scripts/check-m6`(`scripts/layout-diff URL`) | 全要素の矩形を Chrome の `getBoundingClientRect` と比べる(JavaScript なし) |
| M7 JavaScript | `scripts/check-m7`、`scripts/check-m7-sites` | TodoMVC の追加、完了、削除。NHK、GitHub、Yahoo! JAPAN、Zenn を JavaScript ありで Chrome と比べる(読める、配置、リンクをたどって戻る) |

### 確認の結果(2026-11-29、clysm と SBCL の両方)

| | 結果 |
|---|---|
| M1 取得 | 4 ページとも取得できる |
| M2 パース | html5lib-tests のトークナイザ 7032 件、tree construction 1784 件をパス |
| M3 スタイル | 3 サイトの全要素の計算済みスタイルが Chrome と一致(差分 0) |
| M4 表示、M5 閲覧 | 対象の全ページで「読める」の確認をパス。リンク、スクロール、戻る、進むがウィンドウで動く |
| M6 レイアウト | 矩形の一致率: gigamonkeys 100%、cliki.net 99.5%、Hacker News 99.7%、paulgraham 100%、lisp-lang 98%、lem-project 100%、common-lisp.net 100%、Wikipedia 99.1%(clysm は 95.4%)。どのサイトも「読める」をパス。float の対象は、はじめ `www.gnu.org/software/emacs/` だったが、確認した環境から `www.gnu.org` に接続できないので `www.cliki.net` に入れ替えた(gnu.org のページは、Web アーカイブの版を `scripts/mirror-page.py` でローカルに写したもので比べて、両方の処理系で 100%) |
| M7 JavaScript | `scripts/check-m7`、`scripts/check-m7-sites` | TodoMVC の追加、完了、削除。NHK、GitHub、Yahoo! JAPAN、Zenn を JavaScript ありで Chrome と比べる(読める、配置、リンクをたどって戻る) |

### 確認の結果(2026-11-29、clysm と SBCL の両方)

| | 結果 |
|---|---|
| M1 取得 | 4 ページとも取得できる |
| M2 パース | html5lib-tests のトークナイザ 7032 件、tree construction 1784 件をパス |
| M3 スタイル | 3 サイトの全要素の計算済みスタイルが Chrome と一致(差分 0) |
| M4 表示、M5 閲覧 | 対象の全ページで「読める」の確認をパス。リンク、スクロール、戻る、進むがウィンドウで動く |
| M6 レイアウト | 矩形の一致率: gigamonkeys 100%、Hacker News 99.7%、paulgraham 100%、lisp-lang 98%、lem-project 100%、common-lisp.net 100%、Wikipedia 99.1%(clysm は 95.3%)。`www.gnu.org/software/emacs/` は、確認した環境から `www.gnu.org` に接続できなかった(`scripts/check-m6` ではこの項目だけ失敗する)。サイトは動いていて、Web アーカイブは 2026-11-29 にも取得できている。アーカイブの版(2026-11-24 と、2026-11-29 に取得させた版)を `scripts/mirror-page.py` でローカルに写したもので比べると、どちらの版も両方の処理系で 100% で「読める」もパスする |
| M7 JavaScript | TodoMVC(ES6、React)の追加、完了、削除が Chrome と同じ結果。JavaScript ありの矩形の一致率は下の表。どのサイトも「読める」をパスし、リンクをたどって戻れる |

最終のゴールの 4 サイト(Wikipedia、GitHub、Yahoo! JAPAN、Zenn のトップと記事)と NHK は、`scripts/check-m7-sites` で clysm と SBCL の両方が「読める」「配置が同じ」「たどれる」をパスする。JavaScript ありの Chrome との矩形の一致率:

| サイト | SBCL | clysm |
|---|---|---|
| Wikipedia(Common Lisp) | 99.2% | 98.0% |
| NHK | 99.6% | 99.6% |
| GitHub(cxxxr/clysm) | 99.5% | 99.4% |
| Yahoo! JAPAN | 88〜93% | 91% |
| Zenn トップ | 98.9% | 98.7% |
| Zenn 記事 | 96.9% | 96.9% |

同じ内容で比べるには `scripts/snapshot-diff URL` を使う。Chrome がスクリプトを実行して組み立てた文書を保存し、それを両方がスクリプトなしでレイアウトして比べる。この方法では Yahoo! JAPAN 98.9%(clysm も 98.9%)、Zenn 99.9%、GitHub 99.6%、NHK 99.6%、Wikipedia 99.2% である。

Yahoo! JAPAN は読み込みごとに広告とニュースの流れの記事が変わる。広告の部分は比べず(`--ignore`)、残る差は記事の違い(見出しの行数など)による。Chrome 同士で 2 回読み込んで比べても 91〜94% である。

`scripts/chrome-ref.mjs` は、Chrome の計算済みスタイル、矩形、スクリーンショットを DevTools プロトコルで取る。環境変数 `CLAIRN_CACHE` にディレクトリを指定すると、取得した応答をそこに置いて使い回す(開発用)。

## ソース

| パス | 内容 |
|---|---|
| `src/url.lisp`、`src/encoding/`、`src/net/` | URL(WHATWG)、文字コード(WHATWG Encoding)、HTTP/1.1 と取得 |
| `src/dom.lisp`、`src/html/` | DOM、HTML のトークナイザと tree construction |
| `src/css/` | CSS の構文、セレクタ、値、プロパティ、カスケード、計算済みスタイル |
| `src/layout/` | ボックス生成、ブロック、インライン、float、配置、テーブル、flex、grid |
| `src/paint/` | ディスプレイリスト |
| `src/regex/`、`src/js/` | ECMAScript の正規表現、JavaScript エンジン |
| `src/script/` | DOM と Web API のバインディング |
| `src/browser/`、`src/main.lisp` | ページの読み込み、ウィンドウの制御、コマンド |
| `src/platform/` | 処理系とホストに依存する部分(`sbcl*.lisp` と `clysm*.lisp` が同じ関数を定義する) |
| `electron/` | clysm 版のウィンドウを開くだけの Electron シェル |
| `tests/`、`scripts/` | テストと、Chrome との比較 |
