# Clairn 技術スタック

**Clairn** は、Common Lisp でフルスクラッチ実装する Web ブラウザである。この文書は、使う技術と設計の基本方針をまとめたものである。

名前は CL(Common Lisp)と Cairn(石を一つずつ積み上げた道標)を合わせたもの。

- 作成日: 2026-11-29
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

## 2. 開発環境

| 項目 | 選択 | 備考 |
|---|---|---|
| 主な処理系 | **SBCL**(2.6.0) | 開発と性能評価に使う |
| 互換性を確認する処理系 | **CCL**、**ECL** | CI で core のテストを実行する |
| 将来のターゲット | **clysm**([cxxxr/clysm](https://github.com/cxxxr/clysm)) | 安定してから検討する(3.4 節) |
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
└── backend/    処理系固有のコード(必要な場合のみ)
```

| 層 | 許可するもの | 目標 |
|---|---|---|
| **core/** | ANSI CL のみ。外部ライブラリも原則として使わない | clysm を含むどの処理系でも動く |
| **platform/** | usocket、cl+ssl、cffi、bordeaux-threads などの互換ライブラリ | SBCL、CCL、ECL で動く |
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

clysm は Lem の作者による Common Lisp → WebAssembly GC コンパイラである。README によると、ANSI テストスイートを 21940 件中 21939 件パスし、Node.js やブラウザ上で動く(この数値は README の記載で、検証はしていない)。

**メインの処理系には採用しない。** 理由は次のとおり。

- CFFI によるネイティブライブラリ(OpenSSL、FreeType、SDL2)の呼び出しができない。ソケット通信にもホスト側のグルーが必要になる。
- 2026年11月に出てきたばかりの若いプロジェクトで、Quicklisp のライブラリとの互換性が分からない。
- リポジトリにライセンスが設定されていない(2026-11-29 時点)。

**将来のサブターゲットとして残す。** core を純 ANSI CL に保っておけば、レンダリングエンジンを Wasm にコンパイルし、`<canvas>` に描画する Web 版のプレイグラウンドを作れる。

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

1. **fixnum の幅を仮定しない。** SBCL では 62 ビットだが、Wasm 系の処理系ではもっと狭いかもしれない。ピクセルは `(unsigned-byte 32)`、座標は明示的な整数型として扱う。
2. **レイアウトの単位は固定小数点の整数にする。** Chromium の LayoutUnit と同じく 1/64 px を単位とする。float の既定の型や丸めの差を避け、テスト結果を処理系間で揃えるためである。
3. **文字の大小変換を自作する。** `char-downcase` や `string-equal` は非 ASCII 文字への挙動が処理系ごとに違う。HTML や CSS の仕様が要求するのは「ASCII だけの大文字小文字無視」なので、`ascii-downcase` などを自作する。
4. **バイトと文字を分ける。** ストリームの external-format に頼らず、入力は `(unsigned-byte 8)` のベクタで受け取る。デコードは core の encoding モジュールで行う。
5. **深い再帰を避ける。** 末尾呼び出しの最適化は保証されておらず、スタックの深さも処理系ごとに違う。DOM の走査やパーサは、ループと明示的なスタックで書く。
6. **型宣言で検査しない。** 型宣言をチェックするかどうかは処理系次第である。検査が必要な箇所には `check-type` や `assert` を使う。
7. **数値の出力を自作する。** `format` による float の出力は処理系ごとに違う。CSS の値などのシリアライズには自前の関数を使う。
8. **core で使わないもの:** スレッド、weak ハッシュテーブル、MOP(closer-mop を含む)、リーダ条件式(`#+` / `#-`)。いずれも ANSI の範囲外であるか、処理系に依存する。

### 5.1 規約が守られているかの確認

- **複数の処理系で CI を回す。** core のテストを SBCL、CCL、ECL の3つで実行する。clysm は安定してから追加する。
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
- **core が外部ライブラリを使ってよいか**: 純 ANSI CL で書かれたユーティリティ(alexandria など)を例外として認めるか。

## 参考

- [cxxxr/clysm](https://github.com/cxxxr/clysm)
- [WHATWG HTML Living Standard](https://html.spec.whatwg.org/)
- [WHATWG URL Standard](https://url.spec.whatwg.org/)
- [WHATWG Encoding Standard](https://encoding.spec.whatwg.org/)
- [CSS Syntax Module Level 3](https://www.w3.org/TR/css-syntax-3/)
- [html5lib-tests](https://github.com/html5lib/html5lib-tests)
