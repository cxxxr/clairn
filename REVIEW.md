# レビューの決まり

コードをレビューするときに見る決まり。`/review-rules` のスキル(`.claude/skills/review-rules/`)と `scripts/review` がこれを読んでレビューする。
GitHub の Claude Code Review を使うときも、main のこのファイルが読まれる。
決まりを足すときは、ID、何を見るか、なぜかを書く。`scripts/lint` やテストが機械で検査できるようになったら、その決まりは
「機械が見るもの」に移し、レビューでは報告しない。

## 報告するもの

### 動く場所

- **P1 clysm と SBCL の両方で動く。** コアは ANSI Common Lisp だけで書く。処理系やホストに依存するもの(`sb-*`、`cffi`、
  ファイルやソケット、スレッド)は `src/platform/` に置く。コアの `#+sbcl` は、なくても動くもの(デバッグの出力、
  ハッシュ表の `:synchronized`)だけ。**なぜ:** 開発は clysm で行い、SBCL とネイティブ版でも同じコードが動く。
- **P2 fixnum は 31 ビット。** ビット演算や乗算で 2^29 を超えうる値(ハッシュ、色の 32 ビット値、ファイルの位置、
  時刻のミリ秒)を `fixnum` と宣言しない。`(unsigned-byte 32)` などにする。**なぜ:** clysm の fixnum は 31 ビットで、
  SBCL では通るテストが clysm で壊れる。
- **P3 深い再帰を避ける。** DOM や箱の木の走査はループで書く(`do-descendants`)。入力の長さや木の深さに比例して
  深くなる再帰(パーサ、正規表現、JSON、ネストした要素)は、明示のスタックにする。**なぜ:** Wasm のスタックは浅く、
  実際のサイトの深い木で落ちる。

### Web の仕様

- **W1 名前の大小は ASCII だけで比べる。** HTML の要素名と属性名、CSS のプロパティやキーワード、URL のスキーム、
  HTTP のヘッダの名前には `ascii-downcase`、`ascii-downcase-char` などを使う。`string-equal`、`char-equal`、`equalp` も
  Unicode の大小を無視するので同じく使わない。**なぜ:** 仕様は ASCII の大小だけを同じとみなす(`K` の Kelvin 記号などが
  一致してしまう)。CL の大小変換の関数そのものは `scripts/lint` が見る。
- **W2 バイトで受けてデコードする。** ネットワークやファイルの入力は `(unsigned-byte 8)` のベクタで受け、
  `clairn/encoding` でデコードする。ストリームの external-format に頼らない。**なぜ:** 文書の符号化は BOM、
  ヘッダ、`<meta>` で決まり、処理系の既定とは関係ない。ストリームから文字を読むことは `scripts/lint` が見る。
- **W3 Chrome と比べて確かめてある。** レイアウトや描画を変えたら、`tests/layout/` に小さい再現があるか、
  `scripts/layout-diff` で比べたことがコミットからわかるか。**なぜ:** 目標は実際のサイトが Chrome と同じに見えること。

### 構成

- **S1 1 つのファイルが 1 つのパッケージ。** 名前はパスから付け、`:use` は `:cl` と `:clairn/util` だけ。
  ほかのパッケージの名前は `:import-from` で一つずつ書く。部品の外が使う名前は入口(`src/<部品>.lisp`)から export する。
  読む順の先のファイルが後のファイルの関数を呼ぶときは、前方宣言か `defvar` に入れた関数で切る(`docs/packages.md`)。
- **S2 コアはコアの外を呼ばない。** コアが閲覧の文脈の外のこと(新しいウィンドウ、ダウンロードの保存先、キー)を求めるときは
  `src/browser/embedder.lisp` のクロージャを通す。スクリプトがブラウザに聞くこと(レイアウト、ネットワーク)は
  `host` 構造体のクロージャを通す。コアが環境変数やユーザーのディレクトリを読まない。**なぜ:** 依存は「アプリ → コア」の
  一方向だけ。パッケージ名の参照は `scripts/lint` が見るが、設定や振る舞いの漏れはレビューで見る。
- **S3 依存ライブラリを増やさない。** 新しい `:depends-on` や `cffi` の外部ライブラリ、`third_party/` を足していないか。
- **S4 アプリの機能を人の指示なしに足さない。** `app/` に新しい機能(タブ、ツールバー、ショートカット、コマンド)が
  入っていたら、指示によるものか確かめる。
- **S5 生成したファイルを手で直さない。** `src/script/prelude-source.lisp`、`indexeddb-source.lisp`、`*-data.lisp`、
  `tables.lisp`、`entities.lisp`、`gpu-shaders.lisp` などが変わったら、元(`src/script/prelude.js`、`scripts/gen-*`)も
  変わっているか。逆に `prelude.js` を変えたのに `prelude-source.lisp` が変わっていなければ、`scripts/gen-script-prelude` の忘れ。

### 名前

- **N1 CL のシンボルと同じ名前の関数を作らない。** テストの名前(`deftest` は関数を定義する)やローカル関数
  (`labels`、`flet`)に `phase`、`labels`、`search`、`position` などを使わない。**なぜ:** SBCL のパッケージロックに当たる。

### テスト

- **T1 変更にはテストがある。** 直した不具合には回帰テスト(`deftest`、`is`、`is-equal`)を、テストのシステム
  (`clairn.asd` の `clairn/tests`、アプリは `clairn/app-tests` など)の `:depends-on` に足してある。
  テストが `tests/data/` を読むときは、リポジトリのルートからの相対パス。
- **T2 テストは時刻や外のネットワークに依存しない。** 実際のサイトを取得するテストや、時計で結果が変わるテストを
  `scripts/test-sbcl` に入れない(サイトの確かめは `scripts/check-m*` に)。

### 書き方

- **D1 コードのコメントと docstring は英語、コミットメッセージと `docs/` は日本語。**
- **D2 `docs/` にコードと一対一の記述を書かない。** 関数の一覧、行番号、終わった作業の進み具合は書かない。説明はコメントか
  docstring に書き、`docs/` には決まりと、コードからは読めない決めた理由だけを書く。
- **D3 Stele の公開シンボルには docstring がある**(`scripts/test-stele-ui` が見る)。

## 報告しないもの

- 機械が見るもの: `clairn/util` の名前の再定義、コアからアプリや Stele への参照、コアの CL の大小変換とストリームからの
  文字の読み込み(`scripts/lint`)、Mallet の規則(`.mallet.lisp`)、コンパイルの警告。
- 好みの問題(名前の付け方、関数の長さ、ループの書き方)。決まりにしたいものはこのファイルに足してから報告する。
- 変更していない行の古い問題。ただし変更がその問題を広げるときは報告する。
