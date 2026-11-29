# 既知の不具合

Clairn を操作して Chrome と比べて見つけた不具合の一覧。発見役(`scripts/explore.py` などで探すエージェント)と
修正役(直すエージェント)は、作業の前にこの文書を読み、作業のあとに更新する。

## 使い方

- **状態**: `修正中`(誰かが直している)、`残り`(見つかったが、まだ誰も直していない)、`直した`(コミットを書く)、
  `扱わない`(理由を書く)。
- 新しい項目は「残り」に足す。症状、Chrome の振る舞い、再現(手順か `tests/` のページ)、関係しそうなコードを書く。
  見つけたら必ず 2 回確かめ、2 枚のスクリーンショットを見比べる(`.claude/skills/explore-bugs/SKILL.md`)。
- 直したら「直した」へ移し、コミットを書く。直しきれなかった部分は「残り」に分けて書く。
- 再現のページは、小さくできたものは `tests/layout/` か回帰テストにする。ここに長い HTML は貼らない。
- 発見役の作業用フォルダ(scratchpad)は消えることがある。必要なことはここに書く。

## 決めること

- **bfcache(back/forward cache)がない。** Chrome は離れたページを保持して戻るときにそのまま出すので、
  戻ったときに入力欄の値(`autocomplete=off` でも)、フォーカス(クリックしたリンク)、スクリプトの状態が残る。
  Clairn は読み込み直す。explore の「戻ったあとのフォーカス」のずれ(NHK、HN、docs.python.org、MDN)と、
  Yahoo! JAPAN の検索欄が戻ると空になるのはこれによる。作るかどうかは未定。

## 修正中

4 回目の発見(2026-11-30)の項目。修正役ごとに分けている。

### CSS の値と clip

- **表に受け継がれる `-webkit-center`。** HN のコメントのページで `<center>` の中の表がすべて中央に寄る。
  Chrome は表の要素で `-webkit-left/center/right` を `start` に戻す(StyleAdjuster)。`src/css/cascade.lisp` の
  `:text-align`。
- **`clip: rect(...)` が効かない。** 隠すための文字(Google の検索結果のスキップリンク、Mercari の赤い箱)が見える。
  `getComputedStyle` も内部の形(`raw fn "rect" ...`)を返す。`src/css/properties.lisp` で `p-raw`。
- **`color-scheme` と `light-dark()`。** `color-scheme: dark` で `light-dark()` が暗い側にならない。MDN の
  ダークモードで文字が黒のまま。
- **`getComputedStyle` の値の形。** カスタムプロパティの `#000` が `#\30 00` になる、`brightness(1.2)` が `1.2px`、
  `transition-duration: 1s` が `1px`、`box-shadow` が `none ...` で始まる、`animation-name` に引用符が付く、
  `grid-template-areas`、`mask-image` のグラデーション、`font-feature-settings` などが空。`src/script/style.lisp`。
- **`prefers-reduced-motion` が常に `reduce`。** Chrome の既定は `no-preference`。`inverted-colors: none` も
  Chrome は一致しない。`src/css/media.lisp`。
- **`mask-image: linear-gradient(...)` が塗りつぶしになる**(`url()` は効く)。

### アニメーション

- **CSS のアニメーションとトランジションが動かない。** `@keyframes` は読むが使われない。
  `animation: fadeIn .4s forwards` で見えるはずの要素が見えないまま。`transitionend`、`animationend` などが来ない。
  `el.animate()` の `fill: forwards` が効かず、`getAnimations()` が空。`src/script/prelude.js` のスタブ。

### canvas と動画

- **canvas の 2D に何も描かれない。** 描く関数はすべて何もしない。`toDataURL()` は `"data:,"`、`measureText` は
  文字数×6。`src/script/prelude.js` の `helpers.canvasContext`。
- **`<video>`/`<audio>` が空白。** `poster` の画像も操作のバーも描かれない。

### SVG と文字

- **SVG の `width="1em"` が 1px になる。** note.com と react-icons のアイコンが消える。`src/css/ua.lisp` の
  `presentational-hints` が HTML の寸法の読み方を使い、単位を捨てる。
- **SVG の `preserveAspectRatio` が効かない**(既定の `xMidYMid meet` でなく引き伸ばす)。Mercari のロゴが
  「merc」で切れるのも関係するかもしれない。
- **ASCII を含まない `unicode-range` の Web フォントを読まない。** アイコンのフォント(私用領域)が豆腐になり、
  Google Fonts の日本語のフォント(分割されたもの)が使われない。`src/browser/fonts.lisp` の `load-web-fonts`。
- **絵文字の組み合わせが分かれる。** 👍🏽 の肌の色、ZWJ の家族、🇯🇵 が別々の字になる。ソフトハイフンで改行しても
  「-」が出ない。URL を `/` の前で改行する(Chrome は後)。

### 暗号と通信

- **`crypto.subtle` に `digest` しかない。** Mercari のトップが「ページの読み込みに失敗しました」になる
  (DPoP の証明に ECDSA P-256 の generateKey、exportKey、sign を使う)。
- **Cookie の有効期限が効かない。** 過去の `expires` で消えず、`Max-Age` や `Expires` で切れない。
  `src/net/fetch.lisp` の `store-cookie`。
- **Referer が iframe の要求にしか付かない。** リンク、画像、fetch、XHR に付かず、fetch に `Origin` がない。
  fetch と画像の `Accept` が HTML のもの。
- **localStorage がメモリにしかない**(起動し直すと消える)。

### レイアウト

- **表の見出しと、スクロールする箱の中の `sticky` が効かない。** `th` の位置の基準が行になっている。
  `src/layout/block.lisp` の `apply-sticky-positions`。
- **フォームの部品の描き方。** `<progress>`、`<meter>` の幅が 0。`<select multiple>`、`size=3` が 1 行の
  ドロップダウンになる。`<legend>` が枠の上に乗らない。色とファイルの入力欄が空。`accent-color` が効かない。
  range のつまみが描かれない。
- **右から左に書く文字。** `dir=rtl`、`direction: rtl` が効かない。`dir=auto` が常に ltr。

### DOM と道具

- **`Range.getBoundingClientRect()`/`getClientRects()` が要素全体の箱を返す。** `src/script/range.lisp`。
- **`<details name=...>` で 1 つだけ開くようにならない。** details の `toggle` に `newState`/`oldState` がない。
- **`location.hash =` で popstate が来ない**(Chrome は popstate、hashchange の順に出す)。
- **道具: 画面のない `wait N` で、1 秒より先のタイマーが動かない**(`run-until-idle` の
  `:ignore-timers-after 1000`)。遅れて起きる振る舞いを explore で比べられない。

## 残り

修正役が直しきれなかったもの、まだ割り当てていないもの。

### 描画と重なり

- インラインの箱(`<span>` など)の z-index と opacity が効かない。
- flex の `order` が描く順に反映されない。
- 3D の変形を 2D として扱う。SBCL で回転した文字が少しぼやける。
- ルート要素の箱より下の点で `elementFromPoint` が null を返す(Chrome は `<html>`)。
- 包含ブロックがスクロールする箱の外にある absolute の箱で、`box-absolute-position` と描く位置が食い違う。
- スクロールする箱(重ね合わせ文脈でないもの)の中の層が、その箱のスクロールバーのつまみを覆うことがある。
- `p/rot.html` でボタンが Chrome より 20px 上(inline-block のベースライン)。
- SVG: filter、回転したグリフ、グラデーション、SVG の中の `<style>`、x/y のリスト、`spacingAndGlyphs`。

### ダイアログ、popover、details

- popover の `::backdrop`。`popover=hint` の入れ子の一部、`<dialog popover>`。フォーカスが外へ出たときに閉じる。
- `::details-content` に付けたスタイルを中身が受け継がない。
- NHK のメニューを開いたとき、Chrome はスクロールする箱にフォーカスを移す(Clairn は最初の `<summary>`)。
  Chrome はスクロールする箱をフォーカスできるとみなしているらしい。

### フォーカスとキー、編集

- 入力欄の中の選択範囲の色は塗るようになったが、キャレットは文字の `|` で描いている。長い値で欄が横に
  スクロールしない。
- テキストエリアの上下の矢印は論理行で動く(折り返した見た目の行でない)。
- contenteditable: 上下の矢印でキャレットが動かない。Ctrl+矢印が単語ごとでない。キャレットを描かない。
- 開いた select の一覧で矢印を動かしたあと、select 自身をクリックして閉じると強調が残る。
- 3 回クリックで段落を選ぶ、選択しながら端でのスクロール、選択した文字のドラッグ&ドロップ、iframe の中の選択。
- ページ全体の選択で、先頭と末尾の改行が Chrome と違う。
- range の欄に `value` 属性がないと `value` が ""(Chrome は "50")。

### スクロール

- 本当のスムーズスクロール(アニメーション)がない。`behavior: smooth` はすぐに動く。
- スクロールする箱の中のスクロールアンカリングがない(ページだけ)。縦方向だけ。
- `scroll-margin`/`scroll-padding` を `scrollIntoView` とフラグメントで使わない。
- 宣言型の Shadow DOM(`<template shadowrootmode>`)がない(MDN のサイドバーの位置が 36px 違う)。
- 遅延と module のスクリプトを実行している間の `document.readyState` が "loading"(Chrome は "interactive")。

### 画像、文書の種類、ダウンロード

- `loading=lazy` の画像を、見えない所でも読み込む。
- SVG を SVG の文書でなく画像の文書として出す。XML をテキストとして出す(Chrome は木)。XHTML を HTML として読む。
- iframe の中のダウンロードと HTML でない応答。
- 読み込み中に失敗する画像の `decode()` が、`error` のあとに拒否される。

### フォーム

- フォームの状態は、フォームの位置、名前、種類、順で照らし合わせる。`--nojs` では戻さない。
- multipart の送信でファイルの欄を送らない。
- iframe の中の `pushState` と移動がセッション履歴に加わらない。
- 1 行の入力欄の既定の枠が 2px の inset(Chrome は細い灰色の線)。`font-size: 16px` の入力欄の幅が 201px
  (Chrome は 207px)。

### スクリプトの API

- Worker: 実行時の例外の行と列(エンジンへの依頼 9)。iframe の中の Worker の一部。SharedWorker と
  Service Worker がない。
- Streams: WPT の "owning" の型と realm をまたぐもの、`Promise.prototype.then` の書き換えが見える、
  バッファを移さず写す。`TextDecoder` が UTF-8 だけ(エンジンへの依頼 10)。
- Compression: brotli がない。圧縮しても小さくならない(無圧縮のブロック)。壊れた gzip の一部を拒否しない。
- `prelude.js` が大きくなった(realm ごとに読む)。読み込みにかかる時間を測っていない。

### コンテナクエリ

- `style()` と `scroll-state()` のクエリ。書字方向(inline-size を常に幅とする)。置換要素と、
  `container-type: size` の flex/grid の auto の高さのサイズの封じ込め。
- GitHub: パンくずの区切りが「|」(Chrome は「/」)、Star のボタンが狭い、More のボタンの表示が
  `animation-timeline: scroll(self)` に頼る。

### Qiita

- 記事のページ: 遅延の画像の高さ(Chrome の参照が読み込んでいない可能性)、Google の広告の iframe の高さが 0。
- 開き括弧を行頭で詰めない(Chrome も詰めない)。`text-spacing-trim` の値を読まない(常に `normal`)。

### その他

- 文字の拡大(Ctrl+プラス)がない。
- `target=_blank` のリンクを同じタブで開く。

## 直した

### 1 回目(Wikipedia、Zenn、NHK などの操作)

- スクロールでサイドバーがちらつく(sticky): 0a124f3
- Wikipedia のサイドバーのリンクで飛ばない: b2c26a3、8f87c16、ffe524b
- fixed の要素の矩形と当たり判定: 2c20b09、15919a3、959b02a、640b9e2
- `pointer-events: none` の文字のリンク: 8b67acd
- 読み込み中の履歴、`replaceState`/`pushState`、`history.length`、再読み込み: 9ff2e2d、7fa81b9、26597cb、cd01e7d
- エンジンのオブジェクトの形の遷移の上限(NHK キッズ): b44046f
- data: URL の「?」: 918b810
- SBCL のキャンバスのクリップ、SVG の `<text>`(GitHub のバッジ): 1d19d10、dd4dc92
- 横スクロール: 39a52c5

### 2 回目(17 件)

- 重なり順(z-index): 05c4c77
- 回転などの変形: 6a15618
- Tab の順、フラグメントでのフォーカス、見える位置へのスクロール、フォーカスの枠: fe495b5、a2eed14、9fcc5bb
- キーでのスクロール量、ラジオボタンの矢印、スクロールする箱のキー、入力欄の選択: d3ac375、eb9e817、1e5027b、51568d9
- モーダルのダイアログ: 6598392
- Web Worker(GitHub の「Go to file」): 480d27d
- フォーム: ダブルクリック b2ec9a9、Enter での送信 57e21cf、CR LF と enctype 2c6ac2f、戻るでの値 7b1688c、
  履歴 1259cf9、aef6af8、入力欄の文字の位置と placeholder 1602e7f
- コンテナクエリ、`min-width: max-content`: 9d4ee0a、b23fb44
- 閉じた details、dialog の toggle、popover、Tab がページの外へ出る、Worker の細部: 81ee741、843ba94、9f2c6c5、
  246b437、8f6176e、8fccc8f

### 3 回目(12 件)

- 要素の `scrollTo`/`scrollBy`/`scrollIntoView`: b34f4f6
- スクロールアンカリング: cddf06d
- 画像の load/error と `naturalWidth`: 4631a4c
- HTML でない応答とダウンロード: 2f33e85
- Qiita のグリッド、大きさ 0 の iframe、約物の詰め: 4694932、61f94ca、73bf93e
- Streams、Compression、`crypto.subtle.digest`、iframe の要求のヘッダー、shadow tree の iframe:
  8f2bfda、90b9f77、29a3497、3ccc91a、1f57ca8
- select、テキストエリア、数値、range、検索の欄のキー、contenteditable の編集:
  558cfc7、2d8f32b、3016e0f、9bab2b0、afe6a68
- マウスの押すと離す、スクロールバーのドラッグ、文字の選択、range のドラッグ、右と中のボタン、
  クリップボード、入力欄と contenteditable のキャレットの位置:
  9f7be21、5446872、98fd95e、5f94b9c、883769c、49d116a、4f05ad0、4408906
- Wikipedia の検索候補が本文の下に描かれる: 重なり順の修正(05c4c77)で直っていた
