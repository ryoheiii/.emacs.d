---
name: x-codex-review-impl
description: 未コミット変更とブランチ差分を Codex CLI でレビューする。実装レビューの依頼、または x-ship の final ゲートで使う。
allowed-tools: Bash, Read, Write, Grep, Glob
---

タスク worktree で実行する。main / master 上では実行しない。

- `step`（既定）は未コミット変更も対象とし、承認記録は作らない。
- `final` は `x-ship` 用。[最終承認の契約](references/final-approval.md) を先に読み、
  未コミット変更がないことを確かめ、レビュー前のブランチ・HEAD・ベースを記録する。

## レビュー材料

[共通手順](../../scripts/codex-review.md) の専用ディレクトリに次をまとめる。

- `git status --porcelain`、`git diff HEAD`、差分に出ない新規ファイルの内容。
- `BASE_BRANCH` は `origin/main`、なければ `main`。
  `git diff --name-status "$BASE_BRANCH"...HEAD` と `git diff "$BASE_BRANCH"...HEAD`。
- 両端の SHA、`git rev-list --left-right --count "$BASE_BRANCH"...HEAD` と
  `git merge-base --is-ancestor "$BASE_BRANCH" HEAD` の結果。
  未統合なら step で明記し、final は統合・再検証まで承認しない。

対象がなければその旨を報告する。共通手順で、要件漏れ・退行・検証不足と両差分の不整合を調べ、
指摘に UNCOMMITTED / BRANCH / BOTH の区別を付けさせる。

修正が承認済みなら [対象別に検証](../../rules/verification.md) し、更新した差分と結果で再レビューする。
final は修正のコミット後に再レビューし、承認された HEAD だけを契約に従って記録する。
報告には範囲、ベース、検証結果、作成した承認記録のパスを含める。
