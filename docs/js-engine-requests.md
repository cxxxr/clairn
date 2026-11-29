# JavaScript エンジンへの依頼

`src/script/`(DOM と Web API のバインディング)を書いていて見つけた、エンジン(`src/js/`)の
不具合と、埋め込み API に足りないものを書く。各項目に最小の再現手順を付ける。
回避策を入れてあるものは、その場所も書く。

## 1. `:global-missing` フックの「ない」の印が文書と違う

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

回避: `src/script/window.lisp` の `window-named-property` が `'clairn.js::%absent` を返している。

## 2. 埋め込み API に出してほしいもの

内部のシンボルを `::` で使っている。API として export してほしい。

- `clairn.js::make-uint8-array`(オクテットのベクタから Uint8Array を作る。fetch / XHR の応答本体)
- `clairn.js::buffer-source-bytes`(ArrayBuffer やビューからオクテットを取り出す。リクエスト本体、TextDecoder 相当)
