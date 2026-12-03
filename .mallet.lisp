;;;; Mallet (github.com/cxxxr/mallet) の設定。scripts/lint が実行する。

(:mallet-config
 (:extends :default)

 ;; :ignore は 1 つだけ書く(Mallet は最後の :ignore だけを使う)。
 (:ignore
  ;; 生成したファイル
  "src/script/prelude-source.lisp"
  ;; bin/stele new のひな形(__NAME__ を置き換える)
  "stele/template/**"
  ;; clysm から移した Stele の GUI フレームワーク、そのテスト、ブラウザと Electron の例
  ;; (clysm では Mallet を通していなかった。ignore-errors、needless-let* など 61 件)
  "stele/ui/**"
  "tests/stele/ui/**"
  "stele/examples/web/**"))
