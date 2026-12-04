---
name: review-rules
description: リポジトリのルートの REVIEW.md の決まりに沿って Clairn の変更をレビューする。「レビューして」「REVIEW.md で見て」「決まりを守っているか確かめて」と頼まれたとき、コミットの前の確かめ、scripts/review から呼ばれたときに使う。引数はなし(作業中の変更)、コミット、範囲(A..B)、ブランチ、PR の番号。
allowed-tools: Read, Grep, Glob, Bash(git diff *), Bash(git show *), Bash(git log *), Bash(git status *), Bash(gh pr diff *), Bash(gh pr view *)
---

# REVIEW.md でレビューする

対象: $ARGUMENTS

## 1. 決まりを読む

`REVIEW.md` を全部読む。報告するのは「報告するもの」の決まりに反するものだけ。「報告しないもの」は報告しない。

## 2. 差分を決める

- 引数なし: `git status --short` と `git diff HEAD`(ステージしたものも含む)。変更がなければ `git show HEAD`。
- コミット(`abc123`): `git show abc123`。範囲(`A..B`)やブランチ: `git diff A...B`(ブランチなら `main...ブランチ`)と `git log A..B`。
- 数字か `#123`: `gh pr diff 123` と `gh pr view 123`。

## 3. 見る

- 変わったファイルの、変わった部分の周りを Read で読む。差分だけで判断しない(宣言、呼び出し元、`defpackage`)。
- 決まりごとに、当てはまるものがあるか見る。とくに次は差分から機械的に探す:
  - P1: `src/` の `platform/` の外に `sb-`、`#+sbcl`、`cffi`、`uiop:`、`open`/`with-open-file` が増えていないか。
  - P2: `fixnum` の宣言と `ash`、`logior`、`*` が近くにないか。
  - P3: 自分を呼ぶ関数で、木やリストの深さだけ深くなるもの。
  - W1: `string-equal`、`char-equal`、`equalp` が名前の比較に使われていないか。
  - S3: `.asd` の `:depends-on`、`define-foreign-library`。
  - S5: 生成したファイルと、その元の変更がそろっているか。
  - T1: `src/` の振る舞いが変わったのに `tests/` に変更がないか。
  - D1: 新しいコメントや docstring が日本語でないか。
- 見つけたものは、もう一度コードを読んで本当に当てはまるか確かめる。確かめられないものは「要確認」として分ける。

## 4. 報告する

日本語で、次の形で出す。何もなければ「REVIEW.md の決まりに反するものはありません」と、見た範囲(ファイル数、コミット)を書く。

```
## 反しているもの

- [P2] src/foo/bar.lisp:123 — (fixnum) と宣言した hash が (ash h 5) で 2^29 を超える。clysm で壊れる。(unsigned-byte 32) にする。

## 要確認

- [S4] app/tabs.lisp:40 — 新しいショートカット Ctrl+K。指示によるものか確かめる。
```

- 1 つの指摘に、ID、`ファイル:行`、何が起きるか、どう直すかを書く。
- 頼まれないかぎり直さない(このスキルはレビューだけ)。
- 決まりにないが重大な不具合(明らかな誤り、テストが落ちる)に気づいたら、「決まりの外」として最後に短く書く。
