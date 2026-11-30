---
name: explore-bugs
description: Clairn をユーザーのように操作して(スクロール、ページ内リンク、リンクと戻る)Chrome と比べ、操作したときの不具合(ちらつき、sticky や fixed が付いてこない、リンクで飛ばない、URL や履歴の誤り)を見つけて直す。「不具合を探して」「サイトを操作して確かめて」「explore」と頼まれたとき、または対象サイトでの操作の確認に使う。
---

# 操作して不具合を探す

`scripts/explore.py` が、同じ入力イベントを Clairn と Chrome に与えて、各ステップのあとの状態を比べる。
見つかったずれを確かめ、小さく再現し、直すのがこのスキルの仕事。

## 0. 既知の不具合を読む

見つかった不具合は GitHub の Issue にある(`gh issue list --limit 200`、`gh issue list --search 語`)。探す前に読み、
すでにある項目は報告し直さない。分野のラベル(`area: …`)と、`site-compat`、`has-draft`、`needs-decision`、
`needs-verification` がある。

- 見つけたものは Issue にする。症状、Chrome の振る舞い、再現(手順か `tests/` のページ)、関係しそうなコードを書く。
  見つけたら必ず 2 回確かめ、2 枚のスクリーンショットを見比べる。
- 直している Issue には自分を assign する。直したらコミットメッセージに `Fixes #N` を書いて閉じる。
  直しきれなかった部分は別の Issue に分ける。扱わないものは理由を書いて `not planned` で閉じる。
- 再現のページは、小さくできたものは `tests/layout/` か回帰テストにする。Issue に長い HTML は貼らない。
- 作業用フォルダ(scratchpad)は消えることがある。下書きの要点は Issue に書く。

## 1. 探す

```sh
python3 scripts/explore.py URL --out DIR          # SBCL。--clysm で clysm(Electron)
python3 scripts/explore.py URL --out DIR --steps FILE   # 操作を自分で決める
```

- 対象を指定されなければ、`docs/tech-stack.md` の表と `scripts/check-m7-sites` のサイトを使う。サイトごとに `DIR` を分ける(1 サイト 30 秒〜数分)。
- 操作はページから作られる: スクロール 3 回と戻し 1 回、ページ内リンク(最大 4 つ)、戻る、同じサイトの別ページへのリンクと戻る。
- `--steps FILE` は 1 行に 1 つ: `scroll DY` | `click-on SELECTOR` | `back` | `forward` | `key NAME` | `wait MS` | `mouse-down X Y [right] [shift]` | `mouse-move X Y` | `mouse-up X Y` | `drag X1 Y1 X2 Y2`(X Y はツールバー 36 px を含むウィンドウの座標。`#` で始まる行は注釈)。疑わしい操作を絞り込んで繰り返すときに使う。
- 終了コードが 1 なら何か見つかった。`DIR/report.md` に一覧、`DIR/report.json` に同じ内容がある。

## 2. 読む

レポートの種類:

| kind | 意味 | よくある原因 |
|---|---|---|
| `url` | 操作のあとの URL が違う | リンクのクリックがたどられない、履歴の誤り |
| `scroll` | ホイールでスクロールした量が違う | スクロール量、スクロールできる高さ |
| `view` | クリック、戻る、進むのあとに見えている部分が違う | フラグメントへ飛ばない、戻ったときに位置を戻さない、`scroll-margin` |
| `moved` | 箱の文書内での動きが Chrome と違う(最初からのレイアウトの差は打ち消してある) | sticky や fixed が付いてこない、スクリプトが動かす箱 |
| `flicker` | Clairn だけ: 入力のあと、次の入力なしに箱の位置が変わった(ウィンドウに一度別の位置で描かれる)。別の文書を読み込んだステップ(リンク、戻る)では、離れてから元の位置に戻った箱だけ(「while the page loaded」と付く) | スクリプトのあとのレイアウトし直しで位置が戻る |
| `incomplete` | 途中で止まった | どちらかのエラー。レポートの末尾の "said:" を見る |

各項目にはスクリーンショット(`DIR/chrome-NN.png` と `DIR/clairn-NN.png`)と再現のコマンドが付いている。**必ず 2 枚の画像を Read で見比べてから判断する。**

本物でないもの:
- 読み込むたびに内容が変わるページ(広告、ニュース)。疑わしいときはもう一度 explore を流し、2 回とも出るものだけを扱う。
- 同じ原因から出る二次的なずれ(スクロール位置がずれれば sticky の位置もずれる)。いちばん早いステップの、いちばん外側の箱から見る。
- Chrome でもスクリプトの都合で URL が変わるもの(遅延読み込みなど)。
- 別の文書を読み込むステップで、スクリプトがページを組み立てるにつれて箱が押し下げられること。Chrome も読み込み中のページを描く(戻るでは、どちらも back/forward cache から組み立て済みのページを出すことがある。Clairn が持つのは今の項目に近い 3 ページまでで、`Cache-Control: no-store` のページは読み込み直す)。そのため、このステップの `flicker` は行き来した箱だけを数える。
- `moved`、`url` などの状態は、入力のあとスクリプトが落ち着いてから読む。Chrome は URL、要素の数、スクロール位置が 1 秒変わらず、最近始まったリクエストが残っていないのを待つ。Clairn は `record-frames` の絵(1.5 秒)のあと、スクリプトが idle になるまで(読み込み中のリクエストも)待つ(別の文書を読み込んだときは最初の読み込みと同じ 8 秒まで)。それでも遅いルーターなどで一度だけ出るずれは、もう一度流して確かめる。

## 3. 再現して原因を突き止める

- まず、レポートに付いている `scripts/clairn-sbcl open URL 操作... "screenshot out.png"` を実行する。`print-url`、`print-scroll`、`eval JS` を挟んで状態を見る(コマンドは `src/browser/window.lisp` の `browser-script-command` と `app/script.lisp` の `run-browser-script`)。
- ウィンドウの描画そのもの(ちらつきなど)は `record-frames on` を最初に入れると、入力ごとにウィンドウが描く絵が `frame STEP N SCROLL [[index,label,x,y,w,h],...]` として出る。`index` はそのステップの絵の中で要素ごとに決まった番号(文書順ではない: 前に要素が入っても変わらない)。本物のウィンドウでは `CLAIRN_WINDOW_TEST="wait 3000;wheel 5;wait 500;shot a.png" scripts/clairn-sbcl open URL`(`src/platform/sbcl-window.lisp`)。
- Chrome 側の同じ操作: `node scripts/chrome-ref.mjs scenario URL STEPS.json 1280 764`(JSON の文字列の配列。`eval JS` と `screenshot FILE` も使える。高さは Clairn のウィンドウ 800 からツールバーの 36 を引いた 764)。`click-on` は要素を(`scroll-behavior: smooth` でも)すぐに見える位置へスクロールし、要素が動かなくなってからクリックする。
- `data:` URL の小さいページで同じことが起きるか確かめる。起きれば、それがテストになる。

## 4. 直して確かめる

- 回帰テストは `tests/browser/window.lisp` の `open-test-browser`(data: URL でページを開く)を使って書く。修正の前に落ちることを確かめる。レイアウトだけの問題なら `tests/layout/` に置いて `scripts/check-layout-tests`。
- 同じ explore をもう一度流し、その項目が消えたこと、新しい項目が増えていないことを確かめる。
- `scripts/test-sbcl`、`scripts/test-clysm`、`scripts/lint` を通し、CLAUDE.md の決まりどおりに日本語でコミットして push する(不具合 1 つにつき 1 コミット)。

## 5. 報告する

Issue を更新する(直したものは閉じ、直しきれなかったもの、新しく見つけたものは Issue にする)。
直したもの、直していないもの(本物と判断したが今回は扱わなかったもの、ノイズと判断したもの)を分けて、ユーザーに伝える。判断の根拠(どの画像で何を見たか)も書く。

## はまりどころ

- ASDF は fasl の新しさを秒単位で比べる。`git stash` などで修正を出し入れして比べるときは、ソースを `touch` してから実行する(同じ秒だと古い fasl が使われる)。
- data: URL の中の `#` はフラグメントの始まりになる(`open-test-browser` は `%23` に置き換える)。日本語を含むなら `<meta charset=utf-8>` を入れる。
- テストの JS で `top`、`name`、`status` などを要素の id にすると、`window` のプロパティと衝突する。
- clysm のテスト実行(`scripts/test-clysm`)にはフォントのキャンバスがないので、ページのレイアウトを伴うテストは `#-clysm` にする。
