# レビューの決まり

- コアは ANSI Common Lisp だけで書く。処理系やホストに依存するものは `src/platform/` に置く。
- clysm の fixnum は 31 ビット。2^29 を超えうる値を `fixnum` と宣言しない。
- 深い再帰を避ける(Wasm のスタックは浅い)。木の走査はループで書く(`do-descendants`)。
- HTML、CSS、URL、HTTP の名前の大小は ASCII だけで比べる。`string-equal`、`char-equal`、`equalp` を使わない。
- 入力は `(unsigned-byte 8)` のベクタで受け、`clairn/encoding` でデコードする。
- コアがコアの外のことを求めるときは `embedder` か `host` のクロージャを通す。コアは環境変数を読まない。
- 依存ライブラリを増やさない。
- アプリ(`app/`)の機能を人の指示なしに足さない。
- 生成したファイルを手で直さない。`prelude.js` を変えたら `prelude-source.lisp` も作り直してある。
- CL のシンボルと同じ名前のテストやローカル関数を作らない(`phase`、`labels` など)。
- 振る舞いを変えたらテストがある。レイアウトを変えたら `tests/layout/` に再現がある。
- コメントと docstring は英語。
- `docs/` にコードと一対一の記述(関数の一覧、行番号、進み具合)を書かない。
- `scripts/lint` が見るもの(`clairn/util` の名前の再定義、コアからアプリへの参照など)は報告しない。
