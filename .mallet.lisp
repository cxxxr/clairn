;;;; Mallet (github.com/cxxxr/mallet) の設定。scripts/lint が実行する。

(:mallet-config
 (:extends :default)

 ;; 生成したファイル
 (:ignore "src/script/prelude-source.lisp")

 ;; 好みの問題で、数が多い(let* は 200 か所以上)
 (:disable :needless-let*)
 ;; ページやスクリプトの誤りで止まらないために、わざと使っている
 (:disable :no-ignore-errors)
 ;; 誤検出が多い:
 ;; - unused-imported-symbols: パッケージを一つのファイルで定義し、別のファイルで
 ;;   使う(src/layout/box.lisp、src/script/package.lisp)。#-clysm の中を読まない
 ;; - no-eval: clysm の js:eval や、case の節の :eval を cl:eval と見なす
 ;; - unused-variables: macrolet や defmacro の展開の中で使う変数を見ない
 (:disable :unused-imported-symbols)
 (:disable :no-eval)
 (:disable :unused-variables)

 ;; case の節の (:if ...) を if と見なす
 (:for-paths ("src/js/eval.lisp" "src/js/scope.lisp")
   (:disable :missing-else)))
