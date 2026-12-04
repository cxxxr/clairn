# パッケージとファイル

ソース(`src/`、`app/`、`stele/`)もテスト(`tests/`)も、「1 つのファイルが 1 つのパッケージを定義する」形で書き、
ASDF の `package-inferred-system` で読む。この文書はその決まりを書く。

## clysm と package-inferred-system

clysm は同梱の ASDF(本物)でシステムを読むので、ASDF の `package-inferred-system` をそのまま使える。
`clysm build`(`scripts/test-clysm`、`scripts/clysm-build` が使う)も、主システムが package-inferred で、
同じ `.asd` に `:components` で並べた従来のシステムが混ざっていても読める(SBCL と clysm の両方で確かめた)。
ファイルごとのシステムになっても、`clysm build` は全体を 1 つのモジュールにまとめるので、ファイルの間の呼び出しは遅くならない。

## 決まり

- **名前はパスから付ける。** `src/css/cascade.lisp` のパッケージは `clairn/css/cascade`。
  package-inferred-system ではパッケージ名がそのままシステム名になる(主システム `clairn` の `:pathname` が `src/`)。
  ほかのディレクトリも同じで、主システムごとに `.asd` がある: `app/` は `clairn-app`(`clairn-app.asd`、`clairn-app/tabs`)、
  `stele/` は `stele`(`stele.asd`、`stele/backend`)、`tests/` は `clairn-tests`(`clairn-tests.asd`、`clairn-tests/js/api`)。
- **ファイルの先頭で `defpackage` し、すぐ `in-package` する。** ほかのファイルで `in-package` しない。
- **`:use` は `:cl` と `:clairn/util` だけ。** ほかのパッケージの名前は `:import-from` で一つずつ書く。
  ほかのファイルが使う名前は `:export` する。ASDF は `:use` と `:import-from` から依存を読み取るので、
  `:serial t` や `:depends-on` は書かない(パッケージの接頭辞 `pkg:name` だけで参照すると依存が読まれない)。
- **部品の入口は `src/<部品>.lisp`(パッケージ `clairn/<部品>`)。** 部品の外が使う名前を中のファイルから
  `:import-from` して `:export` し直すだけで、コードは書かない。nickname は付けない。
- **主システム `clairn` は `:components` を持たない。** `:depends-on` に入口の名前(`"clairn/browser"`、
  `"clairn/main"` など)を書くだけ。
  名前を `:import-from` できないとき(同じ名前をそのファイルでも定義するなど)は、接頭辞 `pkg:name` のまま参照し、
  依存だけを名前のない `(:import-from :pkg)` で書く(例: `src/crypto/hash.lisp` の `clairn/platform`)。
- **部品の中の名前を外から `::` で使っていたら**(テストなど)、入口ではなく、定義しているファイルのパッケージで書く
  (`clairn/crypto/aes::aes-expand-key`)。入口は外に見せる名前だけを持つ。
- **生成するファイル**(`tables.lisp` など)は、生成するスクリプトが `defpackage` も出す。
- `scripts/lint` が「`clairn/util` の名前を定義しない」を検査する(各ファイルのパッケージが `clairn/util` を `:use` するため)。

## ファイルや部品を足すとき

1. ファイルの先頭に `defpackage` を書き、名前はパスから付ける。使う名前を `:import-from` し、ほかのファイルが使う名前を `:export` する。
2. 部品の外が使う名前は、入口 `src/<部品>.lisp` の `:import-from` と `:export` にも足す。新しい部品は入口を作り、
   使うシステム(主システム `clairn` か `clairn/core`)の `:depends-on` に入口を書く。
3. 読む順の先のファイルが後のファイルの関数を使うときは、下の「循環の切り方」のどれか(多くは前方宣言)で切る。
4. `scripts/test-sbcl`、`scripts/test-clysm`、`scripts/lint`、`scripts/check-layout-tests`、`scripts/clysm-build` を通す。

テストのファイルを足すときは、下の「テスト」の決まりに従い、`clairn.asd` のテストのシステムの `:depends-on` に足す。

## テスト

`tests/` のファイルも 1 ファイル 1 パッケージで、package-inferred のシステム `clairn-tests`(`clairn-tests.asd`、
`:pathname "tests/"`)が読む。`tests/js/api.lisp` のパッケージは `clairn-tests/js/api`。

- **`clairn.asd` のテストのシステムは名前を残す。** `clairn/core-tests`、`clairn/html-tests`、`clairn/js-tests`、`clairn/tests`、
  `clairn/app-tests`、`clairn/stele-tests` などは scripts(`test-sbcl`、`test-clysm`、`test-native`)が使うので、
  中身を「テストする部品と、ファイルのシステムを実行する順に並べた `:depends-on`」にした
  (`(:feature (:or :sbcl :clysm-native) "clairn-tests/browser/gpu")` のように条件も書ける)。
  ファイルの依存はすべて前を向くので、ASDF が読む順は並べた順のままで、`deftest` が `*tests*` に登録する順も変わらない
  (`scripts/run-shards` のプロセスへの分け方はこの順で決まる)。
- **`.asd` を分けた理由。** ASDF は `clairn-tests/js/api` を主システム `clairn-tests` の `.asd`(`clairn-tests.asd`)から探す。
  `clairn.asd` の中に置くと、`clairn.asd` を先に読んでいないときに見つからない(`clairn-app.asd` と同じ)。
  `clairn-tests.asd` は Clairn のパッケージの登録のために `(find-system "clairn" nil)` で `clairn.asd` を読ませる。
  clysm の `--asd clairn.asd` は同じディレクトリの `.asd` をすべて読む。
- **アプリと Stele のテストも同じシステムに置く**(`clairn-tests/app/window`、`clairn-tests/stele/backend`)。
  依存の向きはファイルの `defpackage` が決めるので、コアのテストがアプリや Stele を読むことはない。
  `scripts/lint` の検査(`tests/app/` と `tests/stele/` のほかに `clairn-app/`、`stele/` を書かない)もそのまま効く。
- **`:use` は `:cl` と `:clairn/test`(`deftest`、`is`、`is-equal`)、もとから使っていたファイルは `:clairn/util`。**
  テストする部品の名前は `:import-from` で一つずつ書く。
  接頭辞(`clairn/js/realm::make-realm` など)だけで使うパッケージは、名前のない `(:import-from ...)` で依存を書く。
  ホストごとのファイル(`clairn/platform/sbcl-font::` など)を接頭辞で使うときは、依存は `:clairn/platform` にする
  (入口が features でホストのファイルを読むので、clysm で SBCL のファイルを読もうとしない)。

## 循環の切り方

読む順の先のファイルが後のファイルの関数を呼ぶときは、次のどちらかで切る。

- **前方宣言。** 後で定義する名前を最初に使うファイルが、「Forward declarations」の注釈を付けた別の `:export` に書き、
  定義するファイルがそこから `:import-from` して定義する。シンボルが同じなので、呼び出しの形も実行時のコストも変わらない。
  js、script、browser はこれで切っている。マクロが束縛する変数や番兵のような、定義のない共有の名前も同じ形で 1 つのシンボルに保つ。
- **`defvar` に入れた関数。** 仕様の構造そのものの相互再帰(ブロックのレイアウトが flex や grid を呼び、それらがまたブロックを呼ぶ)は、
  先のファイルが `(defvar *layout-flex-box* nil)` を持って `funcall` し、定義するファイルが定義の直後に `setf` で入れる。
  呼び分けが `case` で書かれていて総称関数にできず、ファイルをまとめると 1 万行を超えるため。変数に入れるだけのファイルは
  ほかから `:import-from` されないことがあるので、部品の入口が名前のない `(:import-from ...)` で読ませる(`src/layout.lisp`)。

`let` で束縛するだけの特殊変数を別のファイルのシンボルにすると動的な束縛が効かなくなる。コンパイルの警告(「lexical binding of
the symbol」)が出たら、定義するファイルから import する。
