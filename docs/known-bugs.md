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

いまは修正役を動かしていない(2026-11-30 に止めた)。

## 残り

4 回目の発見(2026-11-30)のうち、まだ main に入っていないもの。

### 修正役のブランチにあって取り込んでいないもの

- **`getComputedStyle` の値の形**と **`color-scheme`/`light-dark()`**(MDN のダークモード)。ブランチ
  `worktree-agent-a16ba4fd2a7fc8bda` の 94e96eb と b6bdf62。アニメーションの修正(7b503cb)と `transition`/`animation`
  の一括指定の読み方が衝突する(アニメーションは値を構造で持ち、こちらは文字列で持つ)。アニメーションの形に
  合わせて載せ直す必要がある。残る差: カスタムプロパティをトークンから組み立て直す(`1.50  .5em` が `1.5 0.5em`)、
  ダークの select と checkbox と `graytext` の色。

### 下書きだけあるもの(scratchpad、消えることがある)

- **`prefers-reduced-motion` が常に `reduce`**(Chrome は `no-preference`)。`inverted-colors: none` も Chrome は
  一致しない。`src/css/media.lisp`。下書き `scratchpad/w5/p5.py`。アニメーションが入ったので `no-preference` にできる。
- **`mask-image: linear-gradient(...)` が塗りつぶしになる**(`url()` は効く)。下書き `scratchpad/w5/p6.py`
  (背景だけをマスクし、中身はマスクしない)。
- **右から左に書く文字。** `dir=rtl`、`direction: rtl` が効かない、`dir=auto` が常に ltr、論理プロパティ。
  下書き `scratchpad/lay/controls-and-rtl.patch`(`src/layout/bidi.lisp`、UAX #9 の簡略版。テストなし、
  表と flex は鏡写しにしない)。
- **絵文字の組み合わせが分かれる**(SBCL で ZWJ と VS16 を捨て、カラー絵文字のフォントが HarfBuzz を通らない)。
  ソフトハイフンで改行しても「-」が出ない。`overflow-wrap: anywhere` で URL を 1 文字早く切る(1 文字ずつの幅の
  和で測る)。下書き `scratchpad/w4/p4.py`、`p4b.py`。
- **Cookie の有効期限が効かない**(過去の `expires` で消えず、`Max-Age`/`Expires` で切れない)。Path と Domain、
  Secure、HttpOnly、SameSite も。`src/net/fetch.lisp` の `store-cookie`。下書き `scratchpad/w4/cookies.lisp`
  (テストなし。入れると `tests/http.lisp` の `cookies` の順を、長いパスを先にする)。

### 手を付けていないもの

- **`<video>`/`<audio>` が空白。** `poster` の画像も操作のバーも描かれない。
- **Referer がリンク、画像、fetch、XHR に付かない**(iframe だけ)。fetch に `Origin` がない。fetch と画像の
  `Accept` が HTML のもの。
- **localStorage と Cookie を保存しない**(起動し直すと消える)。
- explore の「戻ったあとのフォーカス」のずれが bfcache だけによるか(HN、docs.python.org、MDN)を確かめていない。

### アニメーション(7b503cb の残り)

- サイトでの確認は取り込みのときに explore と check-m7-sites だけ流した。MDN や Zenn のフェードインを Chrome と
  比べていない。`anim.html` のイベントの順とホバーのトランジションを確かめていない。
- 疑似要素のアニメーション、composite の add/accumulate、置き換えられたアニメーションの自動の除去、
  `transition-behavior: allow-discrete`、iframe の中のアニメーション。`pending`/`ready` がすぐに解決する。
- 窓では動いている間、毎フレームでレイアウトし直す(opacity と transform だけの速い道がない)。
- 画面のない `screenshot` などでは、有限のアニメーションを終わりの状態で、無限のものを適用せずに描く。

### canvas(96f33b3 の残り)

- 合成のブレンドモード(multiply など)を source-over で描く。`strokeText` は近似。`letterSpacing`、`filter`。
  4096×4096 より大きい canvas はビットマップを持たない。Chart.js と Electron の窓で確かめていない。

### SVG と Web フォント(9c5dad1、75fc4d1、ca9a997 の残り)

- SVG の `<image>` とマーカー(SBCL の nanosvg が描かない)。入れ子の `<svg>` の中身を自分の箱で切らない。
- note.com そのものは Chrome と比べていない(同じ書き方の再現のページは一致)。

### Web Crypto(d01e0ef の残り)

- CryptoKey の `structuredClone`(IndexedDB に鍵を置けない)。`FileList` は空の最小限のもの。
- Mercari: ヘッダーが下にずれる、左上の赤い箱、ロゴが切れる(レイアウト)。

### sticky、フォームの部品(2586978、82aee68 の残り)

- date と time の欄が狭い(カレンダーと時計のアイコンがない)。ドロップダウンの select に矢印がない。
  list box で Ctrl/Shift のクリックが選択を切り替えない。不定の progress が動かない。

### DOM(1482e40〜4eed9a5 の残り)

- `Range` と履歴の変更で `scripts/wpt-run` を流していない。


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

### 4 回目(2026-11-30)

- CSS のアニメーション、トランジション、Web Animations: 7b503cb
- `Range` の矩形、`caretPositionFromPoint`: 1482e40
- `<details name>` の排他的なアコーディオン、details の ToggleEvent: ddc7c97
- フラグメントへの移動の popstate: d4f2c51
- 道具: 画面のない `wait N` が先のタイマーも動かす: 4eed9a5
- 表に受け継がれる `-webkit-center`(HN): 4127049
- `clip: rect()`(Google のスキップリンク): dd32589
- `position: sticky`(表の部品、スクロールする箱の中): 2586978
- フォームの部品の描き方(progress、meter、checkbox、radio、range、color、file、list box、legend、`accent-color`): 82aee68
- canvas の 2D コンテキスト: 96f33b3
- SVG の単位付きの `width`/`height`(note.com のアイコン): 9c5dad1
- SVG の `preserveAspectRatio`、Mercari のロゴ(割合の幅の置換要素の min-content): 75fc4d1
- `unicode-range` の Web フォント(アイコンのフォント、日本語のフォント): ca9a997
- Web Crypto(Mercari の DPoP): d01e0ef
