# Clairn 技術スタック

**Clairn** は、Common Lisp でフルスクラッチ実装する Web ブラウザである。この文書は、使う技術と設計の基本方針をまとめたものである。

名前は CL(Common Lisp)と Cairn(石を一つずつ積み上げた道標)を合わせたもの。

- 作成日: 2026-11-29
- 更新日: 2026-11-29(clysm の位置づけを見直し、clysm 向けの platform 実装を追加)
- 状態: ドラフト(未確定の事項は末尾の「未決事項」を参照)

## 1. 基本方針

### 1.1 自作する範囲

ブラウザの「本体」は自作する。OS やセキュリティに近い層はライブラリに任せる。

| 区分 | 対象 | 理由 |
|---|---|---|
| **自作する** | URL、HTTP、文字コード、HTML、CSS、DOM、スタイル計算、レイアウト、ペイント、JavaScript | ブラウザの中核であり、このプロジェクトの目的そのものだから |
| **ライブラリを使う** | TLS | 自作すると安全性を保てない |
| **ライブラリを使う** | ウィンドウと入力 | OS ごとの事情に振り回されるのを避ける |
| **ライブラリを使う** | フォントのラスタライズとシェーピング | 作業量に比べて学べることが少ない |

### 1.2 処理系非依存

開発は SBCL で行う。ただし、コードは **SBCL に依存させない**。

- 中核部分(core)は純粋な ANSI Common Lisp だけで書く。clysm(Common Lisp → WebAssembly GC)を含む、どの処理系でも動くことを目指す。
- 処理系やネイティブライブラリに依存するコードは platform 層に隔離する。
- clysm 向けには、ネイティブライブラリの代わりにホスト(JavaScript)の機能を使う platform 実装を別に用意する(3.5 節)。

## 2. 開発環境

| 項目 | 選択 | 備考 |
|---|---|---|
| 主な処理系 | **SBCL**(2.6.0) | 開発と性能評価に使う |
| 互換性を確認する処理系 | **CCL**、**ECL**、**clysm**([cxxxr/clysm](https://github.com/cxxxr/clysm)) | CI で core のテストを実行する。clysm は初期から加える(3.4 節) |
| サブターゲット | **clysm** | ブラウザ版(`<canvas>` に描画)と、Electron によるデスクトップ版(3.5 節) |
| ビルド | **ASDF** | |
| 依存管理 | **qlot** | |
| テスト | **Rove** または **FiveAM** | どちらにするかは未決 |

## 3. アーキテクチャ

### 3.1 レイヤ構成

```
experimental-browser/
├── core/       純 ANSI CL のみ。I/O、FFI、スレッドを使わない
│   ├── url/        WHATWG URL Standard
│   ├── encoding/   UTF-8、Shift_JIS などのデコーダ
│   ├── html/       トークナイザ、tree construction
│   ├── css/        CSS Syntax Level 3 のパーサ、セレクタ
│   ├── dom/        DOM ツリー(CLOS)
│   ├── style/      カスケード、計算済みスタイル
│   ├── layout/     block、inline、float、flexbox
│   ├── paint/      ディスプレイリスト、ソフトウェアラスタライザ
│   └── js/         JavaScript エンジン(後半フェーズ)
├── platform/   互換ライブラリ経由で OS の機能を使う(SBCL、CCL、ECL で動く)
│   ├── net/        TCP、HTTP クライアントの I/O 部分
│   ├── tls/        TLS
│   ├── font/       フォントの読み込み、グリフのラスタライズ
│   └── window/     ウィンドウ、入力、イベントループ
├── platform-js/ clysm 向け。JavaScript ホストの機能を js パッケージ経由で使う
│   ├── net/        Node.js のソケットと TLS、またはブラウザの fetch
│   ├── font/       Canvas 2D によるグリフの計測と描画
│   └── window/     <canvas> への表示と入力(デスクトップ版は Electron)
└── backend/    処理系固有のコード(必要な場合のみ)
```

| 層 | 許可するもの | 目標 |
|---|---|---|
| **core/** | ANSI CL のみ。外部ライブラリも原則として使わない | clysm を含むどの処理系でも動く |
| **platform/** | usocket、cl+ssl、cffi、bordeaux-threads などの互換ライブラリ | SBCL、CCL、ECL で動く |
| **platform-js/** | clysm の `js` パッケージ(`js:call`、`js:require`、`js:await` など) | clysm で動く |
| **backend/** | `#+sbcl` などの処理系固有コード | 最適化や Wasm ホストとの接続に使う |

### 3.2 core と platform の境界

- core は I/O を一切しない。「バイト列を受け取り、ピクセルバッファを返す」純粋な部分だけを持つ。
- core と platform のやり取りは、core 側で定義する**総称関数のプロトコル**越しに行う。platform 側でメソッドを実装する。

プロトコルの例:

| 総称関数 | 役割 |
|---|---|
| `fetch-resource` | URL を受け取り、レスポンス(ヘッダとバイト列)を返す |
| `glyph-metrics` | グリフの寸法(advance、ascent、descent)を返す |
| `rasterize-glyph` | グリフのビットマップを返す |
| `present-surface` | ピクセルバッファを画面に表示する |

フォントはここで特に注意が必要である。FreeType を直接呼ぶと core が純 Lisp でなくなるので、グリフの情報は必ずプロトコル越しに取得する。

### 3.3 描画の流れ

```
バイト列 → デコード → HTML パース → DOM
                                   ↓
CSS パース → カスケード → 計算済みスタイル → レイアウトツリー
                                             ↓
                ディスプレイリスト → ソフトウェアラスタライズ → ピクセルバッファ
                                                               ↓
                                         platform: SDL2 のテクスチャとして表示
```

### 3.4 clysm の位置づけ

clysm は Lem の作者による Common Lisp → WebAssembly GC コンパイラである。README によると、ANSI テストスイートを 21932 件中 21931 件パスし、Node.js、ブラウザ、Electron の上で動く(この数値は README の記載で、検証はしていない)。ライセンスは MIT である。

**メインの処理系には採用しない。** 開発と性能評価は SBCL で行う。clysm は出力先が WebAssembly GC に固定されたコンパイラで、ネイティブコードなど別のバックエンドに切り替える仕組みはない。CFFI によるネイティブライブラリ(OpenSSL、FreeType、SDL2)の呼び出しもできない。

**サブターゲットとして初期から扱う。** 見送る理由として挙げていた点は、次のように解消できる。

- ネイティブライブラリの代わりに、ホストである JavaScript の機能を `js` パッケージ経由で呼べる。platform 層を JavaScript 向けに実装すればよい(3.5 節)。
- ソケット、サブプロセス、スレッド(グリーンスレッド、Bordeaux Threads)は Node.js 上で動く。
- ASDF と Quicklisp が動き、Alexandria、cl-ppcre、Babel、str は変更なしに読み込める。
- `*features*` に `:clysm` と `:wasm` が入っており、backend/ で `#+clysm` による切り替えができる。

規約(第5章)に合わない書き方を早く見つけるため、clysm は「安定してから」ではなく初期から CI に加える。

### 3.5 clysm 向けの platform 実装

core のプロトコル(3.2 節)はそのままにして、platform-js/ でメソッドを実装する。core のコードは SBCL 版と共通である。

| プロトコル | platform/(SBCL など) | platform-js/(clysm) |
|---|---|---|
| `fetch-resource`(TCP) | usocket | Node.js のソケット(clysm の `socket-stream`) |
| `fetch-resource`(TLS) | cl+ssl | `(js:require "node:tls")`。ブラウザ上では `fetch` |
| `glyph-metrics` | FreeType | Canvas 2D の `measureText` |
| `rasterize-glyph` | FreeType | Canvas 2D の `fillText` と `getImageData` |
| `present-surface` | SDL2 | `<canvas>` の `putImageData`。デスクトップ版は clysm の GUI フレームワーク(Electron) |

呼び出しの例:

```lisp
(js:call (js:require "node:tls") "connect" (js:object "host" host "port" 443))
(js:await (js:call (js:global) "fetch" url))   ; js:async-function の中で
```

注意点:

- ブラウザ上では、HTTP と TLS を自作の実装に通せない(`fetch` がまとめて行う)。core の HTTP パーサを動かしたいときは、Node.js または Electron で動かす。
- Canvas 2D のグリフは FreeType のものと一致しないので、レイアウトの結果は platform ごとに少し変わりうる。揃える必要が出たら、Wasm にコンパイルした FreeType を JavaScript 経由で呼ぶ案もある。

## 4. 各層の技術選定

| 層 | 選択 | 区分 | 備考 |
|---|---|---|---|
| TCP | **usocket** | ライブラリ | ソケットより上は自作する |
| TLS | **cl+ssl**(OpenSSL) | ライブラリ | ここだけは自作しない |
| URL | WHATWG URL Standard 準拠 | 自作 | |
| HTTP | HTTP/1.1(chunked、gzip を含む) | 自作 | 解凍には最初 **chipz** を使う |
| 文字コード | UTF-8、Shift_JIS ほか | 自作 | **babel** で始める案もあったが、処理系非依存の方針に合わせて core で自作する |
| HTML パーサ | WHATWG のトークナイザと tree construction | 自作 | **html5lib-tests** で検証する |
| CSS | CSS Syntax Level 3、セレクタマッチ、カスケード | 自作 | |
| DOM | CLOS で実装 | 自作 | 総称関数とメソッドが DOM と相性が良い |
| レイアウト | block → inline → float → flexbox の順に実装 | 自作 | 単位は 1/64 px の固定小数点整数 |
| ペイント | ディスプレイリストとソフトウェアラスタライザ | 自作 | 出力はピクセルバッファ |
| フォント | **FreeType**(CFFI 経由)、のちに **HarfBuzz** を追加 | ライブラリ | 純 Lisp の zpb-ttf は CFF 形式の OTF を読めず、Noto CJK などの日本語フォントが使えない |
| ウィンドウと入力 | **SDL2**(cl-sdl2) | ライブラリ | ピクセルバッファをテクスチャとして表示するだけに使う |
| 画像 | **pngload**、**cl-jpeg** | ライブラリ | どちらも純 Lisp。あとで自作に置き換えることもできる |
| JavaScript | tree-walking インタプリタから始める | 自作 | 後半フェーズで着手する |

### 4.1 必要なシステムパッケージ

開発マシンでは、`pkg-config` で次の開発パッケージが見つからなかった(2026-11-29 時点)。GUI のフェーズに入る前にインストールが必要になる。

```sh
sudo apt install libsdl2-dev libfreetype-dev libssl-dev
# HarfBuzz を導入する段階で
sudo apt install libharfbuzz-dev
```

## 5. 処理系非依存のためのコーディング規約

ANSI の範囲内で書いても、処理系ごとに挙動が違う箇所がある。core では以下を守る。

1. **fixnum の幅を仮定しない。** SBCL では 62 ビットだが、clysm の fixnum は 31 ビット(`i31ref`、範囲は [-2^29, 2^29))である。ピクセルは `(unsigned-byte 32)`、座標は明示的な整数型として扱う。2^29 以上のピクセル値は clysm では bignum になるので、ピクセルバッファは `(unsigned-byte 32)` の特殊化配列(`(make-array n :element-type '(unsigned-byte 32))`)に持つ。clysm でもこの配列は 32 ビット整数の配列として効率よく表現される。
2. **レイアウトの単位は固定小数点の整数にする。** Chromium の LayoutUnit と同じく 1/64 px を単位とする。float の既定の型や丸めの差を避け、テスト結果を処理系間で揃えるためである。clysm の fixnum でも約 838 万 px まで表せる。
3. **文字の大小変換を自作する。** `char-downcase` や `string-equal` は非 ASCII 文字への挙動が処理系ごとに違う。HTML や CSS の仕様が要求するのは「ASCII だけの大文字小文字無視」なので、`ascii-downcase` などを自作する。
4. **バイトと文字を分ける。** ストリームの external-format に頼らず、入力は `(unsigned-byte 8)` のベクタで受け取る。デコードは core の encoding モジュールで行う。
5. **深い再帰を避ける。** 末尾呼び出しの最適化は保証されておらず、スタックの深さも処理系ごとに違う。DOM の走査やパーサは、ループと明示的なスタックで書く。
6. **型宣言で検査しない。** 型宣言をチェックするかどうかは処理系次第である。検査が必要な箇所には `check-type` や `assert` を使う。
7. **数値の出力を自作する。** `format` による float の出力は処理系ごとに違う。CSS の値などのシリアライズには自前の関数を使う。
8. **core で使わないもの:** スレッド、weak ハッシュテーブル、MOP(closer-mop を含む)、リーダ条件式(`#+` / `#-`)。いずれも ANSI の範囲外であるか、処理系に依存する。

### 5.1 規約が守られているかの確認

- **複数の処理系で CI を回す。** core のテストを SBCL、CCL、ECL、clysm の4つで実行する。clysm では `bin/clysm test` を使う。
- **簡易 lint を用意する。** core/ 以下で `#+`、`#-`、`sb-`、`ccl:` などが使われていたら CI を失敗させる。

## 6. 開発の順序

| フェーズ | 内容 | 主な成果物 |
|---|---|---|
| 1 | URL と HTTP/HTTPS で HTML を取得する | url、encoding、net、tls |
| 2 | HTML をパースし、DOM ツリーをターミナルにダンプする | html、dom |
| 3 | CSS をパースしてカスケードし、計算済みスタイルを出す | css、style |
| 4 | block と inline のレイアウトを実装し、SDL2 のウィンドウにテキストと矩形を描画する | layout、paint、font、window |
| 5 | リンク遷移、スクロール、画像を追加する | |
| 6 | JavaScript を実装する | js |

各段階で REPL から部分ごとに動かして確かめる。

## 7. 未決事項

- **目的**: 学習目的で、仕様を理解しながら作るのか。それとも実際のサイトを見られる実用性を重視するのか。後者なら、FreeType や HarfBuzz を使うことにもっと積極的になる。
- **自作の範囲**: 第1章の線引き(TLS、フォント、ウィンドウはライブラリ)で確定してよいか。
- **JavaScript の位置づけ**: 最初から設計に組み込むか、静的な HTML と CSS が表示できてから着手するか。
- **テストフレームワーク**: Rove と FiveAM のどちらを使うか。
- **clysm 版の形**: ブラウザ版(`fetch` と `<canvas>`。TLS もフォントもブラウザに任せられる)と、Electron 版(Node.js の TLS を使い、自作の HTTP を通せる)のどちらから作るか。
- **core が外部ライブラリを使ってよいか**: 純 ANSI CL で書かれたユーティリティ(alexandria など)を例外として認めるか。

## 参考

- [cxxxr/clysm](https://github.com/cxxxr/clysm)
- [clysm の実装の詳細(JavaScript との連携など)](https://github.com/cxxxr/clysm/blob/main/docs/INTERNALS.md)
- [WHATWG HTML Living Standard](https://html.spec.whatwg.org/)
- [WHATWG URL Standard](https://url.spec.whatwg.org/)
- [WHATWG Encoding Standard](https://encoding.spec.whatwg.org/)
- [CSS Syntax Module Level 3](https://www.w3.org/TR/css-syntax-3/)
- [html5lib-tests](https://github.com/html5lib/html5lib-tests)
