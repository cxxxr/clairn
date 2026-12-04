# ネイティブ GUI エンジン

Clairn のコアを、ブラウザとしてだけでなく、**ネイティブのデスクトップアプリケーションの画面を描くエンジン**としても使う。
この文書は、そのゴール、決めた前提、構成、Clairn と clysm に入れる変更、進める段階を定める。
ここに書いた作業は人間の指示によるもの(CLAUDE.md の「アプリの機能は人間の指示なしに足さない」の指示にあたる)。

- 作成日: 2026-12-02
- 関わるリポジトリ: Clairn(`~/src/clairn`)、clysm(`~/src/clysm`)、Lem の fork(`~/src/clysm-lem`、`frontends/clysm/`)。どれも持ち主が同じで、必要なら自由に変えてよい。
- `~/src/clgui` はこの計画と無関係である。参照しない。

## 1. ゴール

**Zed や Figma のデスクトップアプリのような、速くて見た目の良いネイティブアプリを Common Lisp で作れること。**

- 画面の枠組み(メニュー、ツールバー、サイドバー、タブ、コマンドパレット、インスペクタ、ダイアログ、フォーム)は HTML と CSS で書き、CSS で見た目を自由に変えられる。
- 重い中身(エディタの本文、デザインのキャンバス、大きな表)は、専用の描画の道を持ち、枠組みと同じ画面に合成される。
- 配布物は 1 つの実行ファイルで、Node.js も Electron も要らない(clysm のネイティブ版、`clysm build --target native`)。

速さの目安(段階を進めるときに測る):

| 項目 | 目安 |
|---|---|
| 1 フレーム | 8.3 ms 以内(120 Hz)。少なくとも 16.6 ms(60 Hz) |
| 入力から画面まで | 次のフレームで反映される |
| スクロール、キャンバスのパンとズーム、CSS のアニメーション | スタイル、レイアウト、描画をやり直さず、合成だけで済む |
| 1 文字打ったとき | 変わった行だけをスタイル、レイアウト、描画し直す |

### ブラウザのゴールとの関係

`docs/tech-stack.md` のゴール(実際のサイトが見られること)と前提は変えない。この計画はコアのもう一つの使い道である。

- コアに入れる変更は、ブラウザのマイルストーン(`scripts/check-m4` 〜 `check-m7`、`check-layout-tests`)を壊さない。
- コアの変更は clysm と SBCL の両方で動く書き方にする(tech-stack.md 2.4)。GPU の描画のようにホストに依存するものは `src/platform/` に置く。
- GPU で描くことは tech-stack.md 2.1(ペイントは自作する)に反しない。表示リストを作るところまでがコアで、表示リストを画素にする部分は clysm 版がすでに Canvas 2D に任せているのと同じく、ホストの側である。

## 2. 前提(決めたこと)

| 項目 | 決めたこと |
|---|---|
| 配布する形 | clysm のネイティブ版の実行ファイル。SDL(ウィンドウ、入力、GPU)、FreeType、HarfBuzz を CFFI で呼ぶ |
| 開発する形 | clysm の WebAssembly 版。REPL で動いているアプリを変えられる(ネイティブ版には REPL がない) |
| アプリを書く層 | GUI フレームワーク(CAPI と CLIM に倣ったもの)。はじめは clysm の `ui`(`~/src/clysm/ui/`)で、Clairn 用のバックエンドを新しく書いた。2026-12-04 に Clairn に移した(`stele/ui/`、システム `stele`、パッケージ `stele/ui`。10 節) |
| 見た目 | アプリの CSS とテーマ(`--ui-*` のカスタムプロパティ)。ユーザーが CSS で上書きできるようにする |
| JavaScript | GUI では既定で切る。Lisp から DOM を直接操作する。切ったまま動くことを前提にする |
| 重い中身 | 「ネイティブの要素」(5.6)。CSS のレイアウトで決まった矩形の中に、Lisp が表示リストを直接出す |
| 描画 | 最終的に GPU(5.5)。今のソフトウェアラスタライザは、テストと比較の基準として残す |
| 最初に実際に使う題材 | Lem。clysm 版のフロントエンドが `ui` の上にあり、clairn-backend ができればほぼそのまま動く(7 節) |

## 3. 構成

```
┌──────────────────────────────────────────────────────────────┐
│ アプリ: stele/ui:define-interface、モデル、コマンド                        │
│         ＋ アプリの CSS とテーマ(ユーザーが上書きできる)                │
│         ＋ ネイティブの要素(<editor>、<design-canvas> …)              │
├──────────────────────────────────────────────────────────────┤
│ clysm の ui(バックエンドとの境界は総称関数の集まり)                    │
├──────────────────────────────────────────────────────────────┤
│ clairn-backend(新規): ui の操作を Clairn の DOM の操作にする          │
├──────────────────────────────────────────────────────────────┤
│ Clairn のコア                                                   │
│   DOM → スタイル → レイアウト(flex、grid) → 表示リスト                 │
│   → 層の木 → 合成                                               │
├──────────────────────────────────────────────────────────────┤
│ 描画: GPU(新規) / ソフトウェアラスタライザ(今の sbcl-canvas.lisp)       │
├──────────────────────────────────────────────────────────────┤
│ clysm のネイティブ版 ＋ CFFI: SDL、FreeType、HarfBuzz                 │
└──────────────────────────────────────────────────────────────┘
```

同じアプリは、ブラウザや Electron の上で `ui` の `dom-backend`(Chromium が描く)でも動く。
これを Clairn で描いたものと比べる基準に使える(8 節)。

## 4. 今あるもの(2026-12-02 に調べたこと)

### Clairn(f2ff3f5)

- **DOM は Lisp の構造体**(`src/dom.lisp`)。`make-element`、`set-attribute`、`insert-before`、`remove-node`、
  `set-text-content` を Lisp から直接呼べる。変更は `document-mutation-hook`(`notify`、`src/dom.lisp:222`)で知らされ、
  変わった部分だけスタイルを計算し直す仕組み(`docs/perf.md` の 2026-11-30 の項)につながる。
- **組み込みの単位は `browser`**(`src/browser/window.lisp`)。入力は `browser-page-event`(`:2542`。
  `(:mouse-down x y button)` のようなリスト)、描画は `browser-draw-page`(`:1657`。canvas のページの領域に描く)。
  アプリへの問い合わせは `embedder` のクロージャを通す(`src/browser/embedder.lisp`、`docs/architecture.md`)。
- **表示リストは平らなベクタ**(`src/paint/paint.lisp` の先頭の説明)。`#(:rect …)`、`#(:rrect …)`、`#(:border …)`、
  `#(:text …)`、`#(:image …)`、`#(:shadow …)`、`#(:gradient …)` と、対になった `:layer`/`:unlayer`、`:clip`/`:unclip`、
  `:transform`/`:untransform`、`:fixed`/`:unfixed` など。描くのは `render-display-list`(`:2086`)。
  GPU で描くときも、この種類のまとまりが描画の単位になる。
- **描画は 2 つ**。SBCL とネイティブ版は自前のソフトウェアラスタライザ(`src/platform/sbcl-canvas.lisp`)、
  clysm の Wasm 版は Canvas 2D(`src/platform/clysm-canvas.lisp`)。
- **入力欄、選択範囲、キャレット、編集、`<select>`** は実装済み(`src/script/editing.lisp`、`interaction.lisp` など)。
  **SVG**(`src/browser/svg-*.lisp`)と **`<canvas>` の 2D**(`src/script/canvas.lisp`)もある。
- **ネイティブ版は動く**(`scripts/native-build`、`scripts/clairn-native`、`src/platform/native.lisp`)。ウィンドウ、フォント、
  描画は SBCL 版と同じファイルを使う。clysm の CI(`.github/workflows/clairn.yml`)が Linux と macOS でテストと M4〜M7 を確かめている。
- **速さの記録**(`docs/perf.md`、SBCL): cl-net で render 32 ms、なめらかなスクロールの 1 フレーム 35 ms。
  ページを開く速さが中心で、GUI のような「操作 → 次のフレーム」の記録は TodoMVC の `click-on`、`key`、`type` だけ。
  ネイティブ版の速さの記録はない。

### clysm(df0d595)

- **`ui` のバックエンドとの境界**は `ui/ui.lisp:136` 〜 `:232` の総称関数(`make-element-node`、`make-text-node`、
  `set-property`、`remove-property`、`set-listener`、`insert-node`、`remove-node`、`replace-node`、`request-flush`、
  `event-get`、`event-target-get`、`overlay-container`、`set-global-listener`、`viewport-size`、`write-clipboard` など)。
  実装は `dom-backend`(`ui/dom.lisp`)、`desktop-backend`(`ui/desktop.lisp`)、`sexp-backend`(`ui/sexp.lisp`)。
  新しいバックエンドを書くときは、ブラウザを前提にしない `sexp-backend` がお手本になる。
- **`ui` の本体(`ui.lisp`、`pane.lisp`)は `js:` を使わない。** JavaScript に触れるのは `dom.lisp` と `desktop.lisp` だけ。
  処理系に依存するのは `clysm-mop`(`ui/ui.lisp:365`、`:412`)。
- **`ui` は ASDF のシステムではない。** ビルドのスクリプト(`tools/build-ui-dev.sh` など)がファイルを順にコンパイルする。
- **ネイティブ版**(`docs/NATIVE.md`):
  - CFFI が動く(cl-sdl2、cl+ssl、Clairn の platform 層がそのまま動く)。**構造体の値渡しはない**(cffi-libffi がない)。
  - スレッドは green thread で、一度に 1 つだけ動く。待つとき(ロック、`sleep`、ソケットなど)に切り替わる。
  - REPL、実行中のコンパイル、ヒープイメージ、JavaScript の FFI はない。
  - GC は物を動かさない mark-and-sweep(世代つき)。保守的にスタックを走査する。

### Lem(`~/src/clysm-lem/frontends/clysm/`)

- フロントエンドは `ui` で書かれている。Lem の画面の 1 行が `(column width text style)` の区切りの並びになり、
  行ごとの部品として描かれる。1 文字打つと、ページの 1 行だけが変わる(`src/display.lisp` の先頭の説明)。
  見た目は `lem.css`。

### まだ確かめていないこと

- JavaScript を切った `browser` で、イベントの配送(`dispatch-event`、`src/script/events.lisp:647`)がどこまで動くか。
  配送は `clairn/script` の中にあり、`*window*`(JavaScript の文脈)を前提にしている。
- `ui.css` と `lem.css` を Clairn が Chrome と同じに描くか。
- ネイティブ版のソフトウェアラスタライザの速さが SBCL 版と比べてどうか。
- SDL3 の GPU の API のうち、使う関数がすべて構造体をポインタで渡すか。

## 5. 設計

### 5.1 clairn-backend

`ui` の総称関数を、Clairn の DOM の操作として実装する。

- 置き場所: Clairn の `stele/`(システム `clairn/stele`)。`app/` と同じく、コアの外に置き、依存は
  「stele → コア」の一方向だけにする。`scripts/lint` の依存の検査に加える。
  clysm の `ui` に依存するので、clysm(Wasm 版とネイティブ版)でだけ読む。
- 前もって clysm の `ui` を ASDF のシステムにする(6 節)。
- `set-property` は `dom-backend` の決まり(`ui/dom.lisp` の先頭の説明)に合わせる。`:class` は `class` 属性、
  `:style` と `-` を含む名前は属性、それ以外は要素の状態(`value`、`checked`、`disabled` など)。
- 1 つのアプリは 1 つの `browser` を持ち、`embedder` でアプリのウィンドウにつなぐ。ウィンドウのイベントループは
  Clairn の `app/window.lisp` を参考に、stele/ の側に書く(ブラウザのアプリとは分ける)。

### 5.2 コアに足す入口

- **Lisp の関数をリスナーにする。** `call-listener`(`src/script/events.lisp:611`)は今、JavaScript の関数(`callable-p`)と
  `handleEvent` を持つオブジェクトしか呼ばない。`functionp` のときに Lisp の関数を Clairn の `event` 構造体を引数に呼ぶ分岐を足す。
  JavaScript を切っていても配送が動くようにする(4 節の「まだ確かめていないこと」を先に確かめる)。
- **Lisp で作った文書を表示する。** `browser-navigate` は URL を取る。ネットワークを通さずに、Lisp で組み立てた
  `document` とスタイルシートを `browser` に渡す入口(仮に `browser-show-document`)を足す。
- **アプリのスタイルシート**を文書に足す・差し替える入口。差し替えたときは、今のシートの一覧の扱い(`page-load-sheets`)に合わせて
  計算し直す。

### 5.3 フレームの進め方

- 入力をまとめて受け、垂直同期ごとに「アプリの更新 → スタイル → レイアウト → 表示リスト → 合成 → 表示」を 1 回だけ回す。
- 変わったところだけを処理する。スタイルはすでに部分的に計算し直せる。レイアウトにも、変わった箱に印を付け、
  大きさの決まった箱(`contain: size layout`、大きさを固定したペイン)の外へは広げない仕組みを入れる。
- 表示リストも、変わった箱の部分だけ作り直せるように、箱ごと(少なくとも層ごと)に持つ。

### 5.4 層の木と合成

- スクロールする領域、`transform`、`opacity`、`will-change`、ネイティブの要素を層にする。
- スクロール、キャンバスのパンとズーム、`transform` と `opacity` のアニメーションは、層の位置と行列を変えて合成し直すだけにする。
  ネイティブ版は一度に 1 つのスレッドしか動かないので、このフレームを安く保つことが特に大事である。
- 合成の結果は、ソフトウェアラスタライザでも作れるようにする(テストと比較のため)。

### 5.5 GPU の描画

- 表示リストの項目を、少数の種類の図形に分けて、まとめて描く(Firefox の WebRender、Zed の GPUI と同じ考え方)。
  - 矩形、角丸の矩形、枠: 1 つのシェーダで距離関数を使って描く
  - 影: ぼかしを計算式で描く
  - 文字: FreeType でグリフをアトラス(テクスチャ)に焼き、四角形として描く。HarfBuzz のシェーピングの結果をキャッシュする
  - 画像: テクスチャ
  - グラデーション、マスク、クリップ、パス(SVG)
- GPU の API は **SDL3 の GPU API** を第一の候補にする。Metal、Vulkan、D3D12 を 1 つの C の API で使え、Clairn はすでに SDL を使っている。
  ウィンドウと画像の読み込みには SDL3 を使っている。シェーダはバックエンドごとの形式が要る(SDL_shadercross など)。
- 今のソフトウェアラスタライザは残す。GPU の結果と画素を比べる基準になり、GPU のない環境(CI の Xvfb)でも動く。

作ったもの(2026-12-02、`src/platform/gpu.lisp`):

- キャンバスは「記録する」状態にでき(`canvas-start-recording`)、そのあいだ描画の関数は描かずに操作を記録する。
  ページと UI を描くコードは変えない(どの描画も `canvas-*` の関数を通る)。
- 記録を SDL3 の GPU API で描く。1 つのパイプライン(`src/platform/gpu/quad.vert`、`quad.frag`)が頂点ごとの
  mode で、矩形、角丸の矩形(距離関数)、グリフ(R8 のアトラス、2048×2048 を棚に詰める)、画像(RGBA のテクスチャ)を描く。
  クリップはシザー矩形。シェーダは GLSL で書き、`scripts/gen-gpu-shaders` が SPIR-V(Vulkan)と MSL(Metal)にして
  `gpu-shaders.lisp` に埋める(glslangValidator と spirv-cross。ビルドには要らない)。
- 枠(外側と内側の角丸の矩形の差)、ぼかしのある影(`box-shadow` のぼかし、広がり、inset。ソフトウェアと同じく、
  縁の幅をぼかしの量にして覆う割合を線形に落とす)も mode 1 で描く。グラデーション(線形、放射、円錐。
  タイルの繰り返しも)は mode 5 で、色の位置はフレームごとの RGBA32F のテクスチャに置き、シェーダが
  `gradient-stops-color` と同じに補間する(線形の向きは両方とも単精度に丸める。45 度の縞の境目が同じ側に落ちる)。
  不透明度だけの層(角丸も)は、先に別のパスで透明なテクスチャに描き(premultiplied になる)、mode 4 で不透明度を掛けて合成する。
- シェーダが描かないもの(変形、マスクのある層、画像のタイル、色のグリフ、文字の縁取り)は、
  ソフトウェアで白と黒の上に描き、2 枚の差から alpha と色を求めてテクスチャにし、順番どおりに描く。
  同じ操作(引数と位置とクリップが同じ)のテクスチャはフレームをまたいで使い回す。`*gpu-fallbacks*` に
  ハッシュ表を束縛すると、それを通った操作を種類ごとに数える。`tests/layout/` の 300 ページでは、
  通るのは変形(37)と色のグリフなどの文字(13)だけ。
- ウィンドウは `CLAIRN_GPU=1` で GPU で描く(スワップチェーン)。`CLAIRN_WINDOW_TEST` の `shot` は同じ記録を
  オフスクリーンに描いて読み戻す。
- 画素の差の範囲: 同じページを両方で描いて比べ、**どの画素もチャンネルの差が 32 以下、差が 2 を超える画素が 0.1% 未満**
  (`tests/browser/gpu.lisp`)。`tests/layout/` の 300 ページでは、すべての画素の差が 2 以下だった
  (Radeon 8060S の RADV と llvmpipe で同じ)。ja.wikipedia.org の Common Lisp の記事では 70 万画素のうち 86 画素が 2 を超え、32 を超える画素はない。
- GPU を選ぶ: SDL は X11 のウィンドウを出せる装置を選ぶ。DRI3 のない Xvfb では llvmpipe になる。
  ウィンドウのないテストや測定は `SDL_VIDEO_DRIVER=offscreen` で本物の GPU を使える。

### 5.6 ネイティブの要素

- Lisp のオブジェクトを要素として DOM に置ける。大きさと位置は CSS のレイアウトで決まる。
- 要素は自分の矩形の中に表示リストの項目を直接出し(`#(:text …)`、`#(:rect …)` など)、イベントを受け取る。
  ブラウザの `<canvas>` に近いが、別の画像に描いて貼るのではなく、同じ表示リストと合成に入る。
  だから、ネイティブの要素の上に CSS で書いたポップアップを重ねても自然に描ける。
- エディタの本文、デザインのキャンバス、大きな表はこの上に作る。
- Figma のオートレイアウトはほぼ flexbox なので、デザインする文書の中身のレイアウトにも Clairn の flex と grid を使える。

作ったもの(2026-12-02、`src/native-element.lisp`、`src/browser/native.lisp`、テストは `tests/browser/native-element.lisp`):

- `(attach-native-element element object)` で要素をネイティブの要素にする(`detach-native-element` で戻す)。
  オブジェクトは何でもよく、総称関数 `native-paint`、`native-intrinsic-size`、`native-event` のメソッドを定義する。
- レイアウトでは置換要素(`<img>` と同じ)になり、子は描かない。CSS の width と height が決めないところは
  `(native-intrinsic-size object)` が返す `(values w h)` を使う(NIL なら 300×150)。
- `(native-paint object width height)` は内容の箱の大きさを受け取り、`native-rect`、`native-rrect`、`native-border`、
  `native-text`(`native-font` か、要素の CSS の font-family と font-size から作る `native-element-font` のフォントで書き、幅を返す。どちらも `clairn/native-element` にあり、`native-element-font` は `clairn/browser` からも同じ名前で使える)、`native-image`、`native-clip`、
  `native-item`(任意の項目)で、内容の箱の左上を原点とする座標の項目を出す。項目はページの表示リストに
  `:clip` と `:origin` で囲んで入るので、内容の箱の外は切られ、あとに描くもの(位置指定したポップアップ)が上に重なる。
- 項目は要素ごとに保存し、大きさが変わらないかぎり使い回す。`(native-invalidate element)` は描き直しだけを求め、
  レイアウトはしない。周りの箱は保存した項目(`:paint-kept`)をそのまま使う。
  `(native-size-changed element)` は `native-intrinsic-size` が変わったことを伝え、その部分だけをレイアウトし直す。
  ブラウザにはドキュメントの plist の `:native-hook` を通して伝わる(レイアウトのたびにブラウザが入れる)。
- イベントはページが扱う前にオブジェクトへ渡り、`native-event` が真を返すとページは何もしない。
  形は `(:mouse-down x y button count ctrl shift alt meta)`、`(:mouse-up x y button ctrl shift alt meta)`、`(:mouse-move x y)`、
  `(:wheel dx dy x y)`、`(:key name ctrl alt shift)`、`(:text string)`、`(:text-editing string start length)`、
  `(:focus)`、`(:blur)` で、x と y は内容の箱の座標。
  `:key` の名前は、文字を打つキーなら Shift を当てない文字(`:A`、`:|1|`、`:|,|`、`:/`。Shift+`,` は `:|,|` と shift が真)、
  ほかは `:return`、`:escape`、`:left`、`:page-up`、`:f1`〜`:f12` など。英字はいつも `:key` で来る(打った `:text` も来る)。
  数字と記号は Ctrl か Alt を押しているときだけ `:key` で来て、ほかは `:text` だけ。
  当たり判定はページと同じ(上に重なる要素があればそちらに行く)。押すとキーのフォーカスを得て(`native-focused-element`)、
  ほかを押すと失う。プログラムからは `(setf native-focused-element)` で与える(Stele では要素への `node-call` の
  `"focus"`、`"blur"`)。与えると要素の外の DOM のフォーカスは外れ、DOM のフォーカスが外に移るとオブジェクトに `(:blur)` が行く。押しているあいだの移動と離すのは、外に出てもその要素に行く。
- IME の変換中の文字(preedit)は `(:text-editing string start length)` で来る。オブジェクトが自分で描く(`""` は
  変換中の文字がなくなった。取り消しも同じ)。`start` から `length` 文字が変換中の文節(-1 はない)。確定した文字は
  そのあとに `(:text string)` で来る。`native-caret-rect`(内容の箱の座標の `(x y w h)`)を定義すると、
  IME の候補のウィンドウがそこに出る。
- まだないもの: アクセシビリティ、カーソルの形、要素ごとの層(GPU のテクスチャ)。clysm では試していない。

### 5.7 裏で動く処理

Zed も画面の更新は 1 つのスレッドで行い、構文解析、検索、LSP、ファイルの読み書きを裏のスレッドで行う。

- 当面: 裏の処理を別のプロセス(または隔離した実行単位)に出し、メッセージでやり取りする。
  画面のスレッドの処理は、1 フレームの予算を超えないように区切る。
- その後: clysm のネイティブ版に OS のスレッドを入れる(6 節)。

### 5.8 見た目をユーザーに開く

- アプリの CSS を外のファイルに置き、ユーザーが上書きできるようにする。
- `--ui-*` のカスタムプロパティをテーマの公開の入口として固定する。

### 5.9 配布

`scripts/ui-package PROGRAM OUT-DIR --name NAME [--icon PNG] [--resources DIR] [--font FILE]...`
が、`scripts/ui-build` で作ったプログラムを別の Linux で動く形にする。`OUT-DIR/NAME/` は
AppDir(`AppRun`、`NAME.desktop`、`NAME.png`)であり、そのまま prefix でもある
(`usr/bin/NAME`、`usr/lib/NAME/`、`usr/share/NAME/`、`.desktop`、hicolor のアイコン)。
`install.sh` が `~/.local` に入れ(`--uninstall` で消す)、`OUT-DIR/NAME-x86_64.tar.gz` が全体を持つ。

- **ライブラリ。** プログラムが開くもの(`src/platform/` の `define-foreign-library` と cl+ssl の
  OpenSSL)と、それらが要るものを入れる。AppImage の excludelist と同じ考えで、走らせる側の
  システムのもの(glibc、libstdc++、GL、Vulkan、DRM、X11 の xcb、Wayland、ALSA、PulseAudio、
  fontconfig、FreeType、HarfBuzz、systemd、D-Bus、libz)は入れない。
- **見つけ方。** clysm のランタイム(`native/rt/rt.c` の `use_bundled_libraries`)が、
  プログラムの横に `../lib/NAME/` があればそれを `LD_LIBRARY_PATH` の先頭に置いて自分を実行し直す
  (glibc は `LD_LIBRARY_PATH` を起動のときにしか読まない)。子のプロセスには元の値を戻す。
  古いランタイムのプログラムには `AppRun` が `LD_LIBRARY_PATH` を与える。
- **リソース。** `stele/window:resource-directory` は `$STELE_RESOURCES` か
  `PREFIX/share/NAME/`(プログラムの位置から求める。作業ディレクトリによらない)。アプリのページの
  URL はこのディレクトリの `file://` で、アプリのスタイルシートもこの URL で読むので、
  `url(logo.png)` や `<img src="logo.png">` が届く。
- **フォント。** フォントは fontconfig が選ぶ(総称の `sans-serif` など)ので、既定ではフォントを
  入れない。`--font` のファイルは `share/NAME/fonts/` に入り、fontconfig にアプリのフォントとして
  足される(`FcConfigAppFontAddDir`。`sbcl-font.lisp`)。
- **Mesa の表示。** X サーバーに DRI3 がないとき(Xvfb、ネットワーク越しの X)、SDL がレンダラーを
  探すときに Mesa の Vulkan ドライバーが info の水準で 2 行書く。`MESA_LOG_LEVEL` がなければ
  `warning` にしてから `SDL_Init` を呼ぶ(`sbcl-window.lisp`)。
- **glibc。** プログラムとライブラリは作った機械の glibc 以降を要る(README.md に書く)。Ubuntu の
  SDL3 は glibc 2.43 の記号を使うので、古いシステムに配るには古い glibc の上で SDL3 を作って入れる。

### 5.10 複数のウィンドウ

`stele/ui:display` に `:window :system` を渡すと、インターフェースを OS の別のウィンドウに出す
(`:window t` はページの中の窓のまま。OS のウィンドウのないバックエンド、ブラウザと Electron では `:window t` と同じ)。

- **プラットフォーム**(`src/platform/sbcl-window.lisp`、SBCL とネイティブ版で共用)。`run-window` が主のウィンドウを開いてループを回し、
  その間 `open-window` がほかのウィンドウを開く。ウィンドウは `os-window`(SDL のウィンドウ、ハンドラ、キャンバス、
  GPU の記録)。SDL のイベントは windowID(どの種類も 16 バイト目)でウィンドウに振り分け、ウィンドウのない
  イベント(`SDL_EVENT_QUIT`)は主のウィンドウへ行く。種類ごとの解釈は `handle-sdl-event` の 1 つの `case` にある
  (IME やドロップのイベントはそこに節を足す)。`(:tick)` はすべてのウィンドウに配る。
  - ハンドラの中で開いたウィンドウは、そのハンドラが返ってから `(:init)` を受けて見える(主のウィンドウと同じ順)。
    閉じる(`close-window`、ハンドラが `:quit` を返す)のも、ハンドラが返ってから。主のウィンドウを閉じると `run-window` が終わる。
  - `set-window-title`、`set-window-size`、`set-window-minimum-size`、`set-window-icon` は省略できる引数にウィンドウを取る
    (既定は今ハンドラが動いているウィンドウ、なければ主のウィンドウ)。`show-file-dialog` の `:window` は親のウィンドウ。
    これまでの 1 つのウィンドウの呼び出しはそのまま動く。
  - `post-window-event` は別のウィンドウに後でイベントを渡す(同じイベントは重ねない)。`raise-window` は前に出してキーボードを渡す。
  - GPU の描画: 1 つの装置がウィンドウごとに `SDL_ClaimWindowForGPUDevice` し、閉じるときに放す。
  - ポップアップ: `open-window` の `:popup :menu`(または `:tooltip`)と `:parent` で、親のウィンドウからの相対の位置
    `:x :y` に `SDL_CreatePopupWindow`(Wayland の xdg_popup)で開く。親と一緒に閉じる。メニューに使う(5.11)。
  - `CLAIRN_WINDOW_TEST`: `window N` で以後の手順を N 番目のウィンドウ(1 が主)に送る。`windows` は開いているウィンドウの題を出す。
- **ui のバックエンド**(`stele/`)。ウィンドウごとに `application`(BROWSER、文書、`clairn-backend`)を持つ。
  ほかのウィンドウのバックエンドは主のウィンドウのバックエンド(primary)を指し、アプリのもの(flush の求め、終わり、
  クリップボード、エラー、コマンドのキー)は primary にある。`stele/ui:*backend*` は主のウィンドウのもの 1 つのまま。
  - バックエンドをウィンドウごとにした理由: `ui` はコンポーネントとリスナーごとに作ったときのバックエンドを覚えている
    (`observer-backend`、リスナーの閉包)。それで、描き直しはそのウィンドウの文書にノードを作り、リスナーはそのウィンドウの
    バックエンドで動き、そこから開いたダイアログやメニューはそのウィンドウのオーバーレイに出る(`ui` の `shown-here-p`)。
    `viewport-size`、`set-title`、`overlay-container`、`node-rect` も、バックエンドを見るだけでウィンドウごとに正しくなる。
    1 つのバックエンドで複数の文書を扱うと、総称関数のどれもが「どの文書か」を別に知る必要がある。
  - 状態(`defstate`、モデル、`autorun`)はプログラムに 1 つ。`stele/ui:flush` はどのウィンドウの観察者も動かすので、
    あるウィンドウのフレームで flush したら、ほかのウィンドウに `(:refresh)` を送り、そのフレームでページを整えて描く。
  - ほかのウィンドウの閉じるボタンは `stele/ui:quit-interface`(確かめの関数を通す)、主のウィンドウの閉じるボタンは
    これまでどおり `stele/ui:quit-application :confirm t`。`quit-application` はほかのウィンドウも閉じる。
    どのウィンドウで `quit-application` しても主のウィンドウが閉じてアプリが終わる。
  - ウィンドウが動いていないとき(テスト)は、ほかのウィンドウは `application` だけになり、`application-event` で操作する
    (`tests/stele/windows.lisp`)。
  - `stele/dev:restart-application` は、ほかのウィンドウのインターフェースを閉じてから入口を呼び直す。
  - 例: `stele/examples/windows.lisp`(設定のウィンドウで名前と数を変えると、主のウィンドウも変わる)。

### 5.11 メニュー

`stele/ui:install-commands` がメニューバーを作り、開いたメニューは OS のポップアップのウィンドウに出す(GTK、Linux の Electron と
同じ形。dbusmenu や macOS の NSMenu は使わない)。`stele/menus.lisp`、テストは `tests/stele/menus.lisp`、
使い方は [desktop-apps.md](desktop-apps.md) の「メニュー」。

- **メニューバーはページの中の固定の要素**(`.ui-native-menu-bar`、`position: fixed` で上端。`body` に
  `ui-has-menu-bar` を付けて `padding-top: var(--ui-menu-bar-height)`)。ページの外の帯(別の文書、別の
  ブラウザ、ウィンドウを 2 つに分ける)にしなかったのは: 1 つの文書と 1 つのフレームのまま描け、アプリの CSS 変数と
  スタイルシートがそのまま効き、同じレイアウトと文字の描き方で、ズームも一緒に変わる。ウィンドウの高さは
  バーの分だけ足す(`menu-bar-height`)。
- **開いたメニューの 1 段ごとに `application`**(BROWSER と文書)を作り、`open-window :popup :menu` で出す。
  文書にはアプリのスタイルシートと、主のウィンドウの `getComputedStyle` で求めた `--ui-*` の値を写す。
  大きさは中身を測って決める。ポップアップの `clairn-backend` の primary は主のウィンドウのもので、状態は 1 つ。
  項目の有効、チェックは `autorun` で追従する。
- **入力**: ウィンドウのイベントはページに渡す前に `stele/window:*event-filter*`(`menu-event`)を通る。
  メニューが開いている間、または Alt、F10、メニューバーの上の押下はメニューのもので、ページには渡さない。
  SDL はポップアップのメニューにキーボードを渡すので、キーはどちらのウィンドウに来ても同じに扱う。
  主のウィンドウがフォーカスを失い、どのウィンドウもフォーカスを持たなくなったら閉じる(Wayland の popup_done は
  `SDL_EVENT_WINDOW_CLOSE_REQUESTED` になる)。
- **端で向きを変える**: SDL 3.4 の Wayland の xdg_positioner は、親の全体を anchor にし、constraint は SLIDE_X と SLIDE_Y
  だけ(FLIP なし)。X11 も画面の中へずらす(`X11_ConstrainPopup`)。それで、ずらされたこと(Wayland は
  `SDL_EVENT_WINDOW_MOVED` の位置、X11 は見せたあとの `SDL_GetWindowPosition`)を見て、こちらで向きを変えて
  置き直す(右に入らないメニューの中のメニューは左に、下に入らない右クリックのメニューは点の上に、
  バーのメニューは見出しの上に)。軸ごとに 1 回だけ。GNOME の Wayland と XWayland(`SDL_VIDEO_DRIVER=x11`)で確かめた。
- **ポップアップを作れないとき**(ウィンドウなし、失敗、`STELE_MENUS=page`)は、同じコンポーネントを主のページの
  `.ui-native-menu-layer` に重ねて描き、向きを変えるのもページの大きさで決める。テストはこの道を通る。
- **標準のメニュー**: Edit はページにキー(Ctrl+Z など)として送り、View のズームはすべてのウィンドウの BROWSER の倍率を
  変える。ページが取らなかったキー(Ctrl+Q、Ctrl+0 など)は `embedder` の `key-fn` で受ける。
- clysm の `ui` には総称関数 `display-popup-menu` を足した(`popup-menu` が、バックエンドがページの外に出せればそちらを使う)。

## 6. clysm に入れる変更

| 変更 | 理由 |
|---|---|
| `ui` を ASDF のシステムにする(`ui` の本体、`sexp-backend` などを部品に分ける) | Clairn の Stele(`stele/`)が `--system` で依存できるようにする |
| ネイティブ版のビルドに、自分で書いた C のファイルを含められるようにする | GPU の API の値渡しの構造体や、細かい呼び出しを C の小さな中継で済ませる |
| CFFI での構造体の値渡し | ネイティブ版は関数の型ごとに C を書き出すので、その延長で足せるはず。上の C の中継で足りるなら後回し |
| OS のスレッド | 裏の処理を本当に並列に動かす。スレッドごとの割り当て領域、全スレッドを止める点(セーフポイント)、GC のスタックの走査をスレッドごとに |

## 7. 段階

各段階の終わりに、ブラウザのマイルストーンの検査(`scripts/check-m4` 〜 `check-m7`、`check-layout-tests`)も通す。

| 段階 | 内容 | 終わりの条件 |
|---|---|---|
| 0 測る | GUI のための測り方(8 節)と、Zed を模した題材の画面を作る | 題材で、1 フレームの段階ごとの時間と、入力から画面までの時間が出る |
| 1 動かす | 5.1、5.2、6 節の `ui` の ASDF 化 | `ui` の `examples/todo/` と題材の画面が、clairn-backend でネイティブ版として動く |
| 2 部分だけ | 5.3、5.4 | スクロールが合成だけで済む。1 文字打ったとき、変わった行だけを処理する |
| 3 GPU | 5.5(SDL3 へ移る、グリフのアトラス) | 題材の画面の 1 フレームが 8.3 ms 以内。ソフトウェアラスタライザとの画素の差が決めた範囲に収まる |
| 4 ネイティブの要素 | 5.6。題材の本文をネイティブの要素で描く | 題材の本文(1 万行)を、要素の木で描くより速く描け、打つ、スクロール、選択が同じに動く |
| 5 裏の処理 | 5.7、6 節の OS のスレッド | 題材で、裏のスレッドが検索をしている間も入力のフレームが 8.3 ms 以内 |

Lem(`~/src/clysm-lem` のブランチ `feat/clysm-native-clairn`)は、段階の条件から外し、最後に総合の確かめとして使う
(2026-12-02 に決めた)。Lem に固有の事情(拡張を使うときに読み込む、ページの worker を使う、1 回のビルドに 50 分)に
時間を取られ、確かめたいこと(ネイティブの要素、裏の処理)は題材の画面で 9 分のビルドで確かめられるため。

### 進み具合

- [x] 設計(この文書)
- [x] 段階 0(2026-12-02): 題材 `stele/examples/editor.lisp`、窓なしで測る `stele/examples/bench.lisp`、
  ウィンドウでのフレームごとの記録 `CLAIRN_FRAME_LOG`。基準の数字は `docs/perf.md` の 2026-12-02 の項
- [x] 段階 1(2026-12-02): `examples/todo` と題材の画面がネイティブ版で動く。できたものは下の「段階 1 の進み具合」
- [x] 段階 2(2026-12-02): スクロールは合成だけ(1 フレーム 1 ms、paint 0)、1 文字打つと変わった行と
  状態バーだけをレイアウトし、変わらなかった行は表示項目を使い回す(1 フレーム 4 ms)。数字は `docs/perf.md` の
  段階 2 の項。パレットを開く操作(248 ms)は残っている
- [x] 段階 3(2026-12-03): GPU で描く(`src/platform/gpu.lisp`)。GPU の画素はソフトウェアの描画とバイト単位で同じ。
  題材(ネイティブ版、RADV、`CLAIRN_NATIVE_BODY=1`、`CLAIRN_BENCH_REPEAT=10`)のすべての操作で、最も遅いフレームまで
  8.3 ms 以内: 本文に打つ 中央値 0 / 最大 1 ms、パレットを開く 2 / 4(はじめは 262 ms)、パレットをスクロール 4 / 6、
  パレットで打つ 5 / 7、本文のスクロール 1 / 1、ドラッグで選択 1 / 1、本文を押す 1 / 1、フォルダーの開閉 3 / 7。
  パレットは clysm の ui の `virtual-list`(見えている行だけを作る、clysm #167)にした。本文を要素の木で描く版(既定)も
  (2026-12-03)最大まで 8.3 ms 以内: 本文に打つ 1 / 6(最初の 1 文字は 165 ms だった)、パレットのスクロール 4 / 7、
  パレットで打つ 6 / 8、フォルダーの開閉 3 / 7(11 だった)。1 行の変化から本文の幅を求め、スクロールする
  グリッドの項目の高さを内容によらないと扱い、GC をフレームの間に寄せた(clysm #171 の `rt_gc_idle` が要る)。
  数字は `docs/perf.md` の 2026-12-03 の項
- [x] 段階 4(2026-12-02): `CLAIRN_NATIVE_BODY=1` で題材の本文 1 万行を 1 つのネイティブの要素
  (`clairn/native-element`)が描く。要素の木で描くのと比べ(ネイティブ版、中央値): 最初のフレーム 595 → 14 ms、
  1 文字 4 → 1 ms、スクロール 2 → 2 ms、ドラッグで選択 3 → 2 ms。打つ、スクロール、選択、Ctrl+P、Ctrl+F が動く
- [x] 段階 5(2026-12-02): `clairn/platform:run-in-background`(SBCL は sb-thread、ネイティブ版は clysm の
  OS のスレッド、clysm #164)。題材の Ctrl+F が 1 万行の検索を裏で動かし(70〜120 ms)、その間に打つフレームは
  中央値 2 ms、最大 4 ms(ネイティブの本文)、要素の木の本文でも中央値 5 ms、最大 11 ms

- [x] 終わりの検査(2026-12-03): `check-m4` 〜 `check-m7` が SBCL、ネイティブ版、clysm(Electron、Xvfb の上)で通り、
  `check-layout-tests` は 304 件すべて通る。M6 の news.ycombinator.com は clysm の 1 回目だけ取得したページが
  1 箱になり、`layout-diff --clysm` でやり直すと 99.7 % 一致

- [x] 総合の確かめ(2026-12-03): Lem(fork のブランチ `feat/clysm-native-clairn`)がネイティブ版で動く。
  コマンド行のファイルを開き(`.lisp` は Lisp モード)、文字と記号と Return を打ち、C-x C-s で保存、C-x b、M-x、
  C-v / M-v とホイールでスクロール、C-x C-c で終わる。フレーム(`CLAIRN_FRAME_LOG`、ネイティブ版): キー 中央値 4 /
  最大 12 ms、文字の入力 3 / 45 ms(45 は最初の 1 フレームの render)、ホイール 3 / 4 ms。SBCL ではすべて 3 ms 以内
  (エディタの描き直しの最大 10 ms)。直したもの: 拡張ごとの `--system` で Lem のファイルが 20 回読まれていた
  (1 つのシステムにして 950 → 358 MB)、ページに `wheel` イベントを出す。残り: ネイティブ版に usocket がなく
  micros につながらない(評価、補完、REPL)、終わるときに `CLAIRN_FRAME_LOG` の最後が書かれない

### 段階 1 の進み具合

- clysm: `ui` は ASDF のシステム `clysm-ui`(`ui/clysm-ui.asd`、`clysm-ui/sexp`、`clysm-ui/dom`、`clysm-ui/desktop`)。
  アプリが実行をまたいで持つテキストの総称関数 `stele/ui:stored-text`、`stele/ui:store-text` を足し、`examples/todo` は
  `js:` を使わなくなった(clysm の PR #160、#162)。
- Clairn のコア(5.2): `browser-show-document`、`browser-set-app-sheets`(`src/browser/document.lisp`)、
  Lisp の関数のリスナー `clairn/script:add-lisp-listener`、スクリプトを動かさないページで DOM のメソッドと
  プロパティを使う `dom-call`、`dom-property`、`set-dom-property`。テストは `tests/browser/lisp-document.lisp`。
- clairn-backend(5.1): `stele/backend.lisp`、ウィンドウとフレーム `stele/window.lisp`。
  テストは `scripts/test-native clairn/stele-tests`(ネイティブ版だけ。Wasm 版のテストにはフォントがない)。
- ページ向けに書いた `ui` のプログラム(`"#app"` に mount するもの)をそのままネイティブ版にする:
  `scripts/ui-build OUT TITLE CSS FILE...`(`stele/install.lisp` がプログラムの前に application を作る)。
  実行をまたぐテキストは `$STELE_DATA`(既定 `~/.local/share/stele/`)のファイル。
- アプリを作る人のコマンド `bin/stele`(どのディレクトリからも使える。clysm は `$CLYSM`、既定 `~/src/clysm`)。
  プロジェクトは ASDF のシステム 1 つ(`:entry-point` が `display` する関数、CSS は `:static-file`、
  ウィンドウの題と大きさは任意の `stele.sexp`)。
  - `new NAME [DIR]`: ひな形(`stele/template/`。メニューとコマンド、一覧、テキスト、ステータスバー)。
  - `run [--watch] [--swank PORT]`: SBCL で動かす(`stele/dev.lisp`)。CSS は保存すると読み直す。
    `--watch` は Lisp のファイルを ASDF で読み直して描き直す。コンパイルの誤りはファイル、フォーム、
    メッセージを出し、ウィンドウは前のコードのまま。`--swank` の評価(`stele eval FORM` も)は
    ウィンドウのスレッドを止めて行い、終わると描き直す。`define-interface` の配置を変えたら
    `(stele/dev:restart-application)`。
  - `build [-O LEVEL] [-o OUT]`: `clysm build --target native`(`flock /tmp/clairn-native.lock`)。
    アプリだけを変えたビルドも全体をやり直す(C の部品をハッシュで覚えても、アプリの 1 文字の変更で
    Wasm の関数の番号がずれ、174 の部品のどれも同じにならなかった)。
  - `package`: `scripts/ui-package` に渡す。
- `examples/todo` はネイティブ版で動く(追加、チェック、保存と次の起動での読み込み。1 フレーム約 10 ms)。
- Chrome との比較: `scripts/ui-compare CSS FILE...`。題材は 30115 の箱、todo は 19 の箱がすべて一致。
- 残り: Lem のフロントエンド(`js:` を 80 か所使う。タイマーと待ち、文字の幅の測り方、クリップボード、
  そして Lem 全体を 1 つのネイティブのプログラムとしてビルドすること)。

## 8. 測り方と確かめ方

- **測る**: `docs/perf.md` の `clairn/stages` の段階(style、layout、paint、render)を、1 フレームごとに出す。
  入力のイベントを受けてから、そのフレームを出し終えるまでの時間も出す。ネイティブ版、SBCL 版、Wasm 版で比べる。
- **題材**: Zed を模した画面。5000 項目のツリー、タブ、1 万行の本文、絞り込みのあるコマンドパレット。
  操作は「1 文字打つ」「パレットで 1 文字絞る」「本文をスクロールする」「ツリーを開く」。
- **見た目を確かめる**: 同じ `ui` のアプリを Chrome(`dom-backend`)と Clairn で描き、`scripts/layout-diff` と同じ方法で
  全要素の矩形を比べる。GPU の描画は、ソフトウェアラスタライザの画像と比べる。
- 速さの記録は `docs/perf.md` に、これまでと同じ書き方で足す。

- 複数のウィンドウ(5.10)を、`CLAIRN_WINDOW_TEST` で SBCL とネイティブ版の 2 つのウィンドウを操作して確かめる
  (`SDL_VIDEO_DRIVER=offscreen`。`CLAIRN_GPU=1` も)。

## 9. 決めていないこと

- clairn-backend のウィンドウのイベントループを、Clairn の `app/window.lisp` とどこまで共有するか。
- Lem のフロントエンドの置き場所: 今の `frontends/clysm/` に Clairn 用の起動を足すか、別のフロントエンドにするか。
- OS のスレッドを入れる時期と、clysm の green thread との関係。
- GUI で JavaScript を使える道を残すか(プラグイン、HTML のヘルプを表示するなど)。

## 10. フレームワークを Clairn に移した(2026-12-04)

clysm の `ui` を、ブラウザ用と Electron 用のバックエンド、エディタの部品、例、テスト、マニュアルごと Clairn に移し、
名前を Stele にそろえた。依存は「Clairn → clysm」の一方向になり、clysm はコンパイラだけを持つ。

- フレームワーク: `stele/ui/`、ASDF のシステム `stele`、`stele/sexp`、`stele/dom`、`stele/desktop`、`stele/editor`(`stele.asd`)。
  パッケージは `UI` から `STELE/UI` に、エディタの部品は `EDITOR` から `STELE/EDITOR` にした。
- MOP と Gray ストリームは `#+sbcl sb-mop:` / `#-sbcl clysm-mop:` のように書き分けたので、フレームワークは素の SBCL でも読める。
  `scripts/ui-sbcl.lisp` が SBCL のパッケージに `CLYSM-MOP`、`GRAY` の名前を足していた細工と、`CLYSM_UI` はなくなった。
- そのため、SBCL で開発する(`stele run`、SLIME)には clysm が要らない。clysm が要るのは `stele build`(ネイティブ版)と、
  ブラウザと Electron のバックエンドだけ。
- マニュアルは `docs/stele/`、テストは `tests/stele/ui/`(`scripts/test-stele-ui`)、ブラウザと Electron の例は `stele/examples/web/`。

