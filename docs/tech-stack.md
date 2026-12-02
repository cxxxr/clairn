# Clairn 技術スタック

**Clairn** は、Common Lisp でフルスクラッチ実装する Web ブラウザである。この文書は、ゴールと、動かせない前提だけを定める。設計(ディレクトリの構成、層の分け方、使うライブラリ、コーディング規約など)は定めない。実装するときに、その時点でいちばん良い方法を選ぶ。

名前は CL(Common Lisp)と Cairn(石を一つずつ積み上げた道標)を合わせたもの。

- 作成日: 2026-11-29
- 更新日: 2026-11-29(ゴールと前提だけに絞り、ゴールを実際のサイトで定めた)
- 更新日: 2026-11-29(M6 の float の対象を `www.gnu.org/software/emacs/` から `www.cliki.net` に入れ替えた。`www.gnu.org` が応答しなくなり、なくなったサイトとして扱うため。3.3 節の入れ替えの決まりによる)

## 1. ゴール

**実際のサイトが見られること。** 学習のための習作ではない。

ゴールは、機能の一覧ではなく、**見られるようになったサイト**で測る。最終のゴールは、次の4つのサイトが clysm と SBCL の両方で見られることである(選んだ理由は 3.3 節)。

| サイト | URL |
|---|---|
| Wikipedia 日本語版の記事 | `https://ja.wikipedia.org/wiki/Common_Lisp` |
| GitHub のリポジトリのページ | `https://github.com/cxxxr/clysm` |
| Yahoo! JAPAN のトップページ | `https://www.yahoo.co.jp/` |
| Zenn のトップページと記事 | `https://zenn.dev/` |

「見られる」とは、次の3つを満たすことを指す。

1. **読める。** 本文のテキスト、画像、リンクがすべて表示され、重なったり、はみ出して隠れたりしていない。
2. **配置が同じである。** 同じ幅のウィンドウで既存のブラウザ(Chrome)と見比べて、段組み、並び順、大きさの関係が同じである。ピクセル単位の一致は求めない(フォントの違いによる折り返し位置の差は許す)。
3. **たどれる。** リンクのクリックで遷移でき、スクロール、戻る、進むができる。

## 2. 前提

次の4つは動かさない。変えるときは、この文書を先に更新する。

### 2.1 ブラウザの中核は自作する

次のものは、既存の実装を使わずに Common Lisp で書く。

URL、HTTP、文字コード、HTML のパース、CSS、DOM、スタイル計算、レイアウト、ペイント、JavaScript エンジン

ホストや既存のブラウザエンジンが持つ HTML パーサ、CSS、レイアウト、JavaScript エンジンを、ページの表示に使うことはしない。

### 2.2 中核でない部分は既存の実装を使ってよい

次のものは自作しなくてよい。品質の高い既存の実装を積極的に使う。

- TLS(自作しない。安全性を保てないため)
- ウィンドウと入力
- フォントのラスタライズとシェーピング
- 圧縮の解凍、画像のデコード

何を使うかは、実装するときに決める。

### 2.3 開発は clysm で行う

日々の開発、テスト、性能評価は clysm([cxxxr/clysm](https://github.com/cxxxr/clysm)、Common Lisp → WebAssembly GC)で行う。

### 2.4 SBCL でも動く

clysm だけでなく、SBCL でもブラウザが動くことを前提とする。あとから対応するのではなく、各マイルストーンを clysm と SBCL の両方で達成する。

clysm ではネイティブライブラリを呼べず、SBCL では JavaScript ホストの機能を使えない。したがって、中核のコードは両方で動く書き方にし、処理系やホストに依存する部分は切り替えられるようにする。その方法は定めない。

## 3. マイルストーン

### 3.1 対象サイト

上から順に進める。各マイルストーンは、**対象サイトのすべてが、clysm と SBCL の両方で**完了の条件を満たしたときに完了とする。どの機能を実装するかは定めない。対象サイトを見るのに必要なものを実装する。

「対象サイトのすべて」とは、下の表にいま載っているサイトのことである。3.3 節の決まりで入れ替えたサイト(入れ替える前の `www.gnu.org/software/emacs/` など)は、完了の条件に含めない。

| | 完了の条件 | 対象サイト |
|---|---|---|
| M1 取得 | URL を与えると、ページの HTML を正しい文字列として得られる | `https://example.com/`(gzip と chunked)<br>`https://wikipedia.org/`(301 のリダイレクト)<br>`https://news.ycombinator.com/`(gzip と chunked)<br>`https://www.aozora.gr.jp/cards/000879/files/127_15260.html`(Shift_JIS。青空文庫の「羅生門」) |
| M2 パース | M1 の4ページから DOM ツリーを作り、ダンプできる。html5lib-tests のトークナイザと tree construction のテストを、スクリプトの実行が要るものを除いて全部パスする | M1 と同じ |
| M3 スタイル | 各要素の計算済みスタイルを出せ、Chrome の開発者ツールが示す値と一致する | `https://example.com/`<br>`https://text.npr.org/`<br>`https://www.sbcl.org/` |
| M4 表示 | ウィンドウに表示され、「読める」を満たす | `https://example.com/`<br>`https://text.npr.org/`<br>`https://www.lispworks.com/documentation/HyperSpec/Body/f_mapc_.htm`(CSS なしの HTML)<br>青空文庫の「羅生門」(日本語、ルビ) |
| M5 閲覧 | 「読める」と「たどれる」を満たす。画像が表示される | Common Lisp HyperSpec(`https://www.lispworks.com/documentation/HyperSpec/Front/index.htm` から関数のページへ行き、戻る)<br>`https://text.npr.org/`(トップから記事へ行き、戻る)<br>`https://www.sbcl.org/` |
| M6 レイアウト | 「見られる」の3つをすべて満たす | `https://gigamonkeys.com/book/`、`https://www.cliki.net/`(float)<br>`https://news.ycombinator.com/`、`https://www.paulgraham.com/avg.html`(table)<br>`https://lisp-lang.org/`、`https://lem-project.github.io/`、`https://common-lisp.net/`(flexbox)<br>`https://ja.wikipedia.org/wiki/Common_Lisp`(最終のゴールの1つめ) |
| M7 JavaScript | 「見られる」の3つをすべて満たす。TodoMVC では、項目の追加、完了、削除ができる | `https://todomvc.com/examples/javascript-es6/dist/`、`https://todomvc.com/examples/react/dist/`(内容を JavaScript で組み立てる)<br>`https://www.nhk.or.jp/`(JavaScript がないと何も表示されない)<br>`https://github.com/cxxxr/clysm`、`https://www.yahoo.co.jp/`、`https://zenn.dev/`(最終のゴールの残り) |

M6 までのサイトは、JavaScript を実行しなくても本文が HTML に入っている。M6 では、JavaScript を実行しない状態の Chrome と見比べる。

### 3.2 対象サイトの調査結果

2026-11-29 に、各ページを HTTP/1.1 で取得して調べた。すべて HTTP/1.1 で 200 を返した。数は、ページの HTML と、そこから読み込まれる CSS の中に出てくる回数である。

| サイト | HTML | CSS | float | flex | grid | table | JavaScript なしで読めるテキスト |
|---|---|---|---|---|---|---|---|
| example.com | 0.6 KB | 0.2 KB | 0 | 0 | 0 | 0 | ある |
| text.npr.org | 6 KB | 2 KB | 0 | 0 | 0 | 0 | ある |
| HyperSpec(mapc のページ) | 10 KB | なし | 0 | 0 | 0 | 0 | ある(画像11個) |
| 青空文庫「羅生門」(Shift_JIS) | 21 KB | 5 KB | 0 | 0 | 0 | 0 | ある(ルビ129個) |
| www.sbcl.org | 3 KB | 4 KB | 2 | 0 | 0 | 0 | ある |
| gigamonkeys.com/book | 8 KB | 3 KB | 4 | 0 | 0 | 0 | ある |
| www.cliki.net | 13 KB | 8 KB | 10 | 0 | 0 | 0 | ある |
| news.ycombinator.com | 33 KB | 7 KB | 0 | 0 | 0 | 4 | ある |
| paulgraham.com/avg.html | 39 KB | なし | 0 | 0 | 0 | 6 | ある(`<font>` を使う古い HTML) |
| lisp-lang.org | 15 KB | 47 KB | 0 | 14 | 0 | 0 | ある |
| lem-project.github.io | 31 KB | 61 KB | 0 | 12 | 0 | 0 | ある |
| common-lisp.net | 48 KB | 55 KB | 2 | 9 | 1 | 0 | ある |
| ja.wikipedia.org の記事 | 368 KB | 243 KB | 37 | 36 | 4 | 7 | ある(約2万字) |
| TodoMVC(2種) | 1 KB | 7 KB | 3 | 1 | 0 | 0 | 外枠だけ |
| www.nhk.or.jp | 6 KB | 241 KB | 12 | 65 | 4 | 0 | ない(27字) |
| github.com/cxxxr/clysm | 359 KB | 3.8 MB | 115 | 872 | 112 | 5 | ある(約2万字) |
| www.yahoo.co.jp | 33 KB | 1.8 MB | 1 | 117 | 3 | 0 | 一部(約800字) |
| zenn.dev | 241 KB | 219 KB | 0 | 432 | 15 | 0 | 一部(約1000字) |

調べたのは、取得できることと、HTML と CSS の中身だけである。それぞれのサイトが実際にどの機能を必要とするかは、表示してみないとわからない。

### 3.3 選んだ理由

- **段階を踏める。** CSS のないページ(HyperSpec)から、float だけ、table だけ、flexbox だけのページを経て、全部を使う Wikipedia に進む。1つ進むごとに、足りないものが1種類に絞られる。
- **内容が変わりにくい。** M6 までの対象には、HyperSpec、青空文庫、Practical Common Lisp(gigamonkeys.com)、Paul Graham のエッセイなど、何年も変わっていないページを多く選んだ。ニュースのサイト(text.npr.org、Hacker News)は内容が毎日変わるが、ページの作りは変わらない。
- **開発中に自分で使う。** HyperSpec、SBCL、Lem、clysm のリポジトリ、Wikipedia は、Clairn を作りながら実際に開くページである。
- **日本語を早い段階で扱う。** 青空文庫の作品は Shift_JIS で、ルビがある。M1 と M4 で扱う。
- **最終のゴールは、日常で使う現在のサイトにした。** GitHub、Yahoo! JAPAN、Zenn は、CSS が大きく(最大 3.8 MB)、JavaScript に強く依存する。これらが見られれば、実用になったと言える。

対象サイトは入れ替えてよい。サイトが大きく作り変えられたり、なくなったり、応答しなくなったりしたら、同じ性質の別のサイトに替えて、この文書を更新する。

- `www.gnu.org/software/emacs/`(float)は、2026-11-29 に応答しなくなったので、ゴールから外して `www.cliki.net` に替えた。

## 4. 当面のゴールに含めないもの

次のものは、上のマイルストーンには含めない。実際のサイトを見るうえで必要になったら、この文書に加えてから着手する。

- HTTP/2、HTTP/3
- GPU による描画
- タブごとのプロセス分離、サンドボックス
- 動画と音声、WebGL、WebAssembly の実行、拡張機能
- JavaScript の JIT コンパイラ
- clysm 版をブラウザのページとして動かすこと

## 5. 確かめてある事実

設計の判断ではなく、実装するときに知っておくとよい事実である。clysm 0.1.902(コミット 24606fb)と開発マシンで、2026-11-29 に確かめた。

- clysm の fixnum は 31 ビットである(`most-positive-fixnum` は 536870911)。SBCL は 62 ビットである。
- clysm で `(upgraded-array-element-type '(unsigned-byte 32))` は `(unsigned-byte 32)` を返す。
- clysm の `*features*` には `:clysm` と `:wasm` が入っている。
- clysm で、Quicklisp から Rove、FiveAM、chipz、pngload、cl-jpeg を読み込める。Rove のテストも実行できる。
- clysm は CFFI でネイティブライブラリを呼べない。代わりに `js` パッケージで JavaScript ホスト(Node.js、Electron、ブラウザ)の機能を呼べる。
- ブラウザのページの中では、`fetch` が CORS の制限を受けるので、任意のサイトを取得できない。Node.js と Electron にはこの制限がない。
- 開発マシンには、SBCL 2.6.0、Node.js 24.21.0、SDL3 と FreeType の開発パッケージがある。OpenSSL と HarfBuzz は共有ライブラリだけがあり、開発パッケージはない。CCL と ECL は入っていない。

## 参考

- [cxxxr/clysm](https://github.com/cxxxr/clysm)
- [clysm の実装の詳細(JavaScript との連携など)](https://github.com/cxxxr/clysm/blob/main/docs/INTERNALS.md)
- [WHATWG HTML Living Standard](https://html.spec.whatwg.org/)
- [WHATWG DOM Standard](https://dom.spec.whatwg.org/)
- [WHATWG URL Standard](https://url.spec.whatwg.org/)
- [WHATWG Encoding Standard](https://encoding.spec.whatwg.org/)
- [RFC 9112: HTTP/1.1](https://www.rfc-editor.org/rfc/rfc9112)
- [CSS Syntax Module Level 3](https://www.w3.org/TR/css-syntax-3/)
- [CSS 2.2(ボックスモデルとレイアウトの基礎)](https://www.w3.org/TR/CSS22/)
- [html5lib-tests](https://github.com/html5lib/html5lib-tests)
- [web-platform-tests](https://github.com/web-platform-tests/wpt)
