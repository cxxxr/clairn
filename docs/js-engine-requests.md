# JavaScript エンジンへの依頼

`src/script/`(DOM と Web API のバインディング)を書いていて見つけた、エンジン(`src/js/`)の
不具合と、埋め込み API に足りないものを書く。各項目に最小の再現手順を付ける。
回避策を入れてあるものは、その場所も書く。

## 1. (解決済み 6190a33)`:global-missing` フックの「ない」の印が文書と違う

`api.lisp` の説明では、フックは値か `:ABSENT` を返す。実装(`compile-core.lisp` の
`global-missing` と `global-get-slow`)は `clairn.js::%absent` と比べるので、`:ABSENT` を返すと
`typeof 未定義の名前` が `"object"` になる(キーワード `:absent` が値として扱われる)。

```lisp
(let ((r (clairn.js:make-realm)))
  (setf (clairn.js:realm-hook r :global-missing) (lambda (name) (declare (ignore name)) :absent))
  (clairn.js:with-realm (r)
    (clairn.js:lisp-string (clairn.js:evaluate "typeof __nothing__"))))
;; => "object"   期待: "undefined"
```

回避は外した(`window-named-property` は `:absent` を返す)。

## 2. (解決済み 6190a33)埋め込み API に出してほしいもの

内部のシンボルを `::` で使っている。API として export してほしい。

- `clairn.js::make-uint8-array`(オクテットのベクタから Uint8Array を作る。fetch / XHR の応答本体)
- `clairn.js::buffer-source-bytes`(ArrayBuffer やビューからオクテットを取り出す。リクエスト本体、TextDecoder 相当)

## 3. 既定のロケールを埋め込み側から決めたい

`navigator.language` は `ja` を返すので、`Intl` と `toLocaleString` の既定のロケールも `ja-JP` で
ないと、サーバが描いたテキストとクライアントが描くテキストが食い違う(Zenn のトップページで
React のハイドレーションが失敗していた: `new Date(...).toLocaleDateString()` が
`2027/1/3` でなく `1/3/2027` になる)。

今は内部の変数 `clairn.js::*intl-default-locale*` を `src/script/binding.lisp` の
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
