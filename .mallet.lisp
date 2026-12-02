;;;; Mallet (github.com/cxxxr/mallet) の設定。scripts/lint が実行する。

(:mallet-config
 (:extends :default)

 ;; 生成したファイル
 (:ignore "src/script/prelude-source.lisp")
 ;; bin/clairn-ui new のひな形(__NAME__ を置き換える)
 (:ignore "ui-backend/template/**"))
