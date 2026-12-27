# JavaScript エンジンへの依頼

`src/script/`(DOM と Web API のバインディング)を書いていて見つけた、エンジン(`src/js/`)の
不具合と、埋め込み API に足りないものを書く。各項目に最小の再現手順を付ける。
回避策を入れてあるものは、その場所も書く。

## 1. (解決済み 6190a33)`:global-missing` フックの「ない」の印が文書と違う

`api.lisp` の説明では、フックは値か `:ABSENT` を返す。実装(`compile-core.lisp` の
`global-missing` と `global-get-slow`)は `clairn/js::%absent` と比べるので、`:ABSENT` を返すと
`typeof 未定義の名前` が `"object"` になる(キーワード `:absent` が値として扱われる)。

```lisp
(let ((r (clairn/js:make-realm)))
  (setf (clairn/js:realm-hook r :global-missing) (lambda (name) (declare (ignore name)) :absent))
  (clairn/js:with-realm (r)
    (clairn/js:lisp-string (clairn/js:evaluate "typeof __nothing__"))))
;; => "object"   期待: "undefined"
```

回避は外した(`window-named-property` は `:absent` を返す)。

## 2. (解決済み 6190a33)埋め込み API に出してほしいもの

内部のシンボルを `::` で使っている。API として export してほしい。

- `clairn/js::make-uint8-array`(オクテットのベクタから Uint8Array を作る。fetch / XHR の応答本体)
- `clairn/js::buffer-source-bytes`(ArrayBuffer やビューからオクテットを取り出す。リクエスト本体、TextDecoder 相当)

## 3. 既定のロケールを埋め込み側から決めたい

`navigator.language` は `ja` を返すので、`Intl` と `toLocaleString` の既定のロケールも `ja-JP` で
ないと、サーバが描いたテキストとクライアントが描くテキストが食い違う(Zenn のトップページで
React のハイドレーションが失敗していた: `new Date(...).toLocaleDateString()` が
`2027/1/3` でなく `1/3/2027` になる)。

今は内部の変数 `clairn/js::*intl-default-locale*` を `src/script/binding.lisp` の
`call-with-window` で `"ja-JP"` に束縛している。API として export してほしい
(レルムごとの設定でもよい)。

## 4. `Date.prototype.toString` のタイムゾーン名がロケールに従わない(軽微)

```js
new Date(1700000000000).toString()
// Chrome(ja): "Wed Nov 15 2023 07:13:20 GMT+0900 (日本標準時)"
// Clairn:      "Wed Nov 15 2023 07:13:20 GMT+0900 (Japan Standard Time)"
```

## 5. `Intl.DateTimeFormat` が知らないロケールを en-US にする(軽微)

```js
new Intl.DateTimeFormat("sv-SE", {timeZone: "Asia/Tokyo"}).format(new Date("2027-01-03T14:59:59Z"))
// Chrome: "2027-01-03"   Clairn: "1/3/2027"
```

`sv-SE` は ISO 形式の日付を得る定石として使われる。

## 6. マイクロタスクの洪水を止められない(ステップ予算が関数呼び出しを数えない)

`step-budget` はループの反復だけを数える(`count-step` は定義だけで、呼び出し側にない)。
ループを持たず、マイクロタスクがマイクロタスクを積み続けるスクリプトは、割り込みフックに
一度も来ないので、`run-jobs` が戻らない。

```js
new Promise(function loop(r) { Promise.resolve().then(function () { loop(r) }) });
```

```lisp
(clairn/js:with-realm (realm)
  (setf (clairn/js:step-budget) 1000
        (clairn/js:interrupt-hook) (lambda () (clairn/js:throw-js-error :error "stop")))
  (clairn/js:evaluate "new Promise(function loop(r) { Promise.resolve().then(function () { loop(r) }) });")
  (clairn/js:run-jobs))      ; 戻らない
```

回避: `src/script/binding.lisp` の `run-jobs-bounded` が、レルムのマイクロタスクのキュー
(`clairn/js::realm-microtasks-head` / `-tail`)を自分で回し、期限を過ぎたらキューを捨てている。
ほしいもの: 関数呼び出しでもステップを数える、または `(run-jobs realm :max-jobs n)` や
期限つきの `run-jobs`。

なお、割り込みフックが呼ばれる前に予算が最大値(536870911)に戻るので、フックの側で
`(setf (step-budget) n)` をし直さないと、次の確認が 5 億ステップ先になる。文書にあると助かる。

## 7. ホストオブジェクトのフックで「列挙されない」「書き込めない」プロパティを表したい

WebIDL の名前付きプロパティには、列挙されないもの(`[LegacyUnenumerableNamedProperties]`:
HTMLCollection の id / name、NamedNodeMap の属性名)がある。いまの `define-host-class` の
フックが出すプロパティはすべて `enumerable: true, writable: true` になるので、OWN-KEYS に名前を
入れると `Object.keys(collection)` や `for (k in collection)` に名前が出てしまう(ブラウザでは
添字だけ)。そのため HTMLCollection の OWN-KEYS は添字だけを返していて、
`Object.getOwnPropertyNames(collection)` に id / name が出ない(WPT
`dom/nodes/Element-getElementsByTagName.html`、`dom/collections/HTMLCollection-own-props.html`)。

また、添字への代入は strict モードで TypeError になるべきだが(`"use strict"; list[0] = x`)、
SET フックは「処理した」か「しない」しか返せない(いまは黙って無視している)。

ほしいもの: OWN-KEYS が返すキーごと(またはクラス全体の名前付きキー)に enumerable を指定する方法と、
SET / DELETE フックが「失敗」(strict なら TypeError)を返す方法。

## 8. (解決済み b44046f)ルートの形の遷移が 512 を超えると、arguments オブジェクトを作れない(内部エラー)

`compile-core.lisp` の `arguments-object-shape` は、オブジェクトのルートの形から
`shape-transition` で length、@@iterator、callee を足して arguments の形を作る。
`shapes.lisp` の `shape-transition` は、遷移が 512 を超えた形では NIL を返す(辞書モードへ
移る合図)が、`arguments-object-shape` はそれを扱わないので、`arguments` を最初に使う前に
空のオブジェクトへ別々の名前を 512 個以上足したページでは、`arguments` を使う関数が
`Internal error: The value NIL is not of type CLAIRN/JS::SHAPE` で失敗する。
最初の `arguments` の前に限られるので、読み込みの早い段階で多くのキーを作るページで起きる。

```js
"use strict";
const keep = [];
for (let i = 0; i < 600; i++) { const o = {}; o["k" + i] = 1; keep.push(o); }
function g() { return arguments.length; }
g(1, 2);   // => Internal error: The value NIL is not of type CLAIRN/JS::SHAPE   期待: 2
```

ページでの影響: https://www.nhk.jp/g/kids/ のアプリ(`DviYOLih.js` の `genericComponent`)が
読み込みの途中で止まり、ページがほとんど描かれない(要素数 Chrome 1915、Clairn 864)。
`?cid=` を URL から消すスクリプトも動かない。`scripts/explore.py https://www.nhk.or.jp/`
で「キッズ」のリンクをたどると見える。回避は入れていない。

直した: エンジンが自分のオブジェクトに与える形(arguments、イテレータの結果、関数、
RegExp とその exec の結果)は `shape-extend` で作る。遷移の上限を見ないので NIL を返さない。
上限はプログラムのキーのためのもので、エンジンが足すキーは決まった少数なので越えてよい。
NHK キッズの要素数は 1915 になり、`?cid=` も消える。

## 9. (解決済み)投げられた例外の行と列を知りたい

`exception-location`(`api.lisp`)が、最後に投げられた値について、投げた文の行と列(1 から、UTF-16)と
ソースの名前を返す。位置は文の先頭(Chrome は式の中の失敗した位置を出すので、メンバの読み取りや代入では
列がずれる)。`stack` の各フレームには、まだ関数の行しか入らない。

ErrorEvent の `lineno` と `colno`(`window.onerror` の引数、Worker の error イベント)に、例外が投げられた
場所の行と列を入れたい。Chrome は `throw` や失敗した式の位置(1 から数える)を出す。今のエンジンでは、
SyntaxError のメッセージの末尾の `(line N)` しか手がかりがない(`src/script/events.lisp` の
`exception-line` がそれを読む)。実行時の例外は 0 になる。`stack` に位置が入るか、エラーオブジェクトか
`js-condition` から行と列を取れる API がほしい。

```js
try { eval("\n\n  foo.bar()") } catch (e) { e.stack }
// => "ReferenceError: foo is not defined"   期待: 行 3、列 3 が分かること
```

## 10. (解決済み)`TextDecoder` が UTF-8 以外の符号化を知らない

`clairn/encoding` に `make-stream-decoder` と `stream-decode`(途中のバイトと ISO-2022-JP の状態を
持ち越す)を足し、`TextDecoder` は UTF-8 以外をこれで復号する。

`new TextDecoder("utf-16le")`、`"shift_jis"`、`"iso-8859-2"` などが RangeError になる。
`TextDecoderStream` はこの `TextDecoder` を使うので、WPT の `encoding/streams/` で
UTF-16 と Shift_JIS などの 28 件が落ちる。`clairn/encoding` は WHATWG Encoding の
符号化を持っているので、ストリーム(`{stream: true}` で途中のバイトを持ち越す)の
デコードを `clairn/encoding` に足して使えるとよい。

```js
new TextDecoder("utf-16le").decode(new Uint8Array([0x41, 0]))   // RangeError; 期待 "A"
new TextDecoder("ascii").encoding                                 // RangeError; 期待 "windows-1252"
```

## 11. (解決済み)ホストオブジェクトの `[[SetPrototypeOf]]` と `[[PreventExtensions]]` をフックしたい

`define-host-class` と `definterface` に `:set-prototype-of` と `:prevent-extensions` を加えた。
Location が使う(`src/script/window.lisp`)。

HTML の Location(と WindowProxy)は exotic なオブジェクトで、`Object.setPrototypeOf(location, x)` は
今のプロトタイプと同じ値でなければ TypeError、`Reflect.setPrototypeOf` は false を返す。
`Object.preventExtensions(location)` は TypeError、`Reflect.preventExtensions` は false を返す。
ホストクラスのフック(get、set、has、delete、own-keys)にはこの二つがないので、Location は
普通のオブジェクトのように変えられてしまう(WPT `the-location-interface/location-prototype-setting-*.html`、
`location-prevent-extensions.html`)。`definterface` のクラスに `:set-prototype-of` と
`:prevent-extensions` のフック(false を返すと失敗)がほしい。

```js
Object.preventExtensions(location)        // 通る; 期待: TypeError
Reflect.setPrototypeOf(location, {})      // true; 期待: false
```

## 12. 同じスクリプトを realm ごとに解析しなおさずに済ませたい(窓 1 つに約 7 MB)

`src/script/loader.lisp` は窓(フレームを含む)を作るたびに prelude(`prelude.js`、約 5000 行)を
`evaluate` する。`run-script` は毎回 `parse-script`、`analyze-program`、`compile-top-level` を通すので、
構文木、scope と var、コンパイルしたクロージャが realm ごとにでき、realm が生きているあいだ残る。
測ると(SBCL、小さな文書を開いた窓 11 個、full GC のあと)窓 1 つに約 7 MB を使い、そのうち
cons が約 2.8 MB(約 18 万個)、simple-vector が約 1.2 MB、function が約 0.5 MB、scope が約 0.5 MB、
shape が約 0.4 MB、var が約 0.3 MB。iframe を一度に 100 個以上作る WPT
(`dom/nodes/Document-characterSet-normalization-2.html`)では、それだけで 800 MB ほどになる(#286)。

ほしいもの: 解析とコンパイルの結果を realm によらない形で持ち、別の realm で同じソースを
実行するときに使い回す方法(例えば `(compile-script source)` が返すものを `(run-compiled x realm)` で
何度でも実行できる)。インラインキャッシュや大域変数の場所が realm を指しているなら、
それは realm ごとの表に分けてほしい。

## 13. 投げられていない Error の、作られた位置を知りたい

Navigation API の navigateerror(`ErrorEvent`)は、intercept() の handler が拒否した値の位置を
`filename`、`lineno`、`colno` に入れる。拒否の値はふつう `new Error(...)` で作られただけで投げられて
いないので、`exception-location`(9.)では位置が分からず、0 と "" になる(`src/script/events.lisp` の
`exception-position`)。Chrome は Error が作られた場所(`new` の式の位置、1 から数える)とスクリプトの
URL を出す。WPT `navigation-api/navigate-event/intercept-reject.html` と
`intercept-multiple-times-reject.html` がこれで落ちる。

ほしいもの: Error オブジェクトから、それが作られたときの行、列、ソースの名前を取れる API
(`stack` の最初のフレームに位置が入るのでもよい)。

```js
const err = new TypeError("a message");   // 2 行目
Promise.reject(err);                      // 期待: err から 2 行目、列 13 とこのスクリプトの URL が分かること
```

## 14. `import()` の約束を、読み込み済みのモジュールでもタスクで解決したい

`dynamic-import`(`src/js/module.lisp`)は、モジュールの読み込み、リンク、評価をその場で済ませて約束を
解決するので、読み込み済みのモジュールの `import()` のあとの処理が、ほかのマイクロタスクと同じ列に
並ぶ。Chrome では、取得済みのモジュールでも、先に並んでいたマイクロタスクがすべて終わったあとになる
(`setTimeout(0)` との前後は一定しない)。Vue のサイトの「戻る」は、この順序でスクロールの位置が変わる
(ルーターが import() のあとに位置を戻す)。

ほしいもの: 埋め込み側が渡すフック(例えば realm の `:queue-module-task`)で、`import()` の読み込みと
約束の解決を後のタスクに回せること。フックがなければ今のままでよい。回避策はまだない。

```js
await import("./m.js");                       // 一度読み込んでおく
const log = [];
import("./m.js").then(() => log.push("import"));
let p = Promise.resolve();
for (let i = 1; i <= 6; i++) p = p.then(() => log.push("m" + i));
setTimeout(() => log.push("t0"), 0);          // 期待: import は m1..m6 のあと   今: import,m1..m6,t0
```
