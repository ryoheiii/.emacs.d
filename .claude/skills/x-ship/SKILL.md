---
name: x-ship
description: タスクブランチを検証・最終レビュー後にマージし、push・CI・後片付けまで行う。ship またはマージ完了までの依頼で使う。
allowed-tools: Bash, Read, Grep, Glob, Edit, Write, Skill, ExitWorktree
disable-model-invocation: true
---

タスク worktree で実行する。[Git 規約](../../rules/git-workflow.md) に従い、
各手順は独立したシェルでも動くようにする。`$ARGUMENTS` は変更概要の補足に使う。
`--no-push` の場合もローカルの後片付けまで行う。

### 1. 開始判定

`git branch --show-current`、`git status --porcelain`、`git log --oneline main..HEAD` を確認する。
main / master、ブランチ未選択、対象なし、想定外の変更なら停止する。コミット済みなら手順3へ進む。

### 2. 論理単位コミット

`git status --porcelain --ignored` で生成物を除外し、依頼範囲だけコミットする。

### 3. 履歴確認

`git log --oneline main..HEAD` で内容と粒度を確認する。明示指示なく履歴を書き換えない。

### 4. 検証

[対象別の検証](../../rules/verification.md) を実行する。失敗したら原因を調べ、
依頼範囲で修正・コミット・再検証する。未解決のままマージしない。

### 5. 最終レビューゲート（fail-closed）

未コミット変更がなく、final の承認記録が現在の HEAD と一致することを確認する。

```bash
set -eu
CURRENT_BRANCH="$(git branch --show-current)"
CURRENT_HEAD="$(git rev-parse HEAD)"
CURRENT_STATUS="$(git status --porcelain)"
case "$CURRENT_BRANCH" in main|master|'') exit 2;; esac
test -z "$CURRENT_STATUS"
BRANCH_SAFE="$(printf '%s' "$CURRENT_BRANCH" | tr '/' '-')"
RECORD=".claude/review-state/final-approval-${BRANCH_SAFE}"
if [ -f "$RECORD" ] && [ "$(cat "$RECORD")" = "$CURRENT_HEAD" ]; then
  echo "final review gate: APPROVED"
else
  echo "final review gate: MISSING_OR_STALE"
  exit 1
fi
```

- `MISSING_OR_STALE` の場合は `/x-codex-review-impl final` を実行して APPROVED を得てから
  このステップを再実行する。**APPROVED なしでマージへ進まない**。
- ドキュメントのみの軽微な変更でゲートを省略したい場合は、ユーザーの明示同意を得て
  省略した旨を最終報告に残す。

### 6. main へ --no-ff マージ

タスク worktree から実行し、後続手順の状態を専用の Git 管理ディレクトリに保存する。
`--no-push` を指定された場合は、このシェルに `SHIP_PUSH=no` を渡す（既定は `yes`）。

```bash
set -eu
SHIP_PUSH="${SHIP_PUSH:-yes}"
case "$SHIP_PUSH" in yes|no) ;; *) exit 2;; esac
MAIN_ROOT="$(dirname "$(git rev-parse --path-format=absolute --git-common-dir)")"
TASK_BRANCH="$(git branch --show-current)"
TASK_WORKTREE="$(git rev-parse --show-toplevel)"
case "$TASK_BRANCH" in main|master|'') echo "停止: タスク worktree が必要です" >&2; exit 2;; esac
SHIP_STATE="$(git rev-parse --absolute-git-dir)/ship-state"
test "$(git -C "$MAIN_ROOT" branch --show-current)" = main
MAIN_STATUS="$(git -C "$MAIN_ROOT" status --porcelain)"
test -z "$MAIN_STATUS"
git -C "$MAIN_ROOT" pull --ff-only origin main
# このステップより前に main が更新されていた場合も検出する。
git merge-base --is-ancestor "$(git -C "$MAIN_ROOT" rev-parse HEAD)" "$TASK_BRANCH"
SUMMARY="$(git log --reverse --first-parent --format=%s main..HEAD)"
test -n "$SUMMARY"
git -C "$MAIN_ROOT" merge --no-ff "$TASK_BRANCH" -m "Merge branch '$TASK_BRANCH'" -m "$SUMMARY"
MERGE_SHA="$(git -C "$MAIN_ROOT" rev-parse HEAD)"
umask 077
printf 'MAIN_ROOT=%q\nTASK_BRANCH=%q\nTASK_WORKTREE=%q\nMERGE_SHA=%q\nSHIP_PUSH=%q\n' \
  "$MAIN_ROOT" "$TASK_BRANCH" "$TASK_WORKTREE" "$MERGE_SHA" "$SHIP_PUSH" > "$SHIP_STATE.tmp"
mv -f "$SHIP_STATE.tmp" "$SHIP_STATE"
```

- 更新後の main がタスクブランチに含まれていなければマージを中止する。
  main を取り込んでテスト・最終レビューをやり直してから再開する。
  rebase は明示指示がない限り行わない。
- コンフリクトが出たら自動解決を試みず、内容を報告して指示を仰ぐ。

### 7. push と CI 確認（`--no-push` 指定時はスキップ）

```bash
set -eu
SHIP_STATE="$(git rev-parse --absolute-git-dir)/ship-state"
test -r "$SHIP_STATE"
# Step 6 が %q で保存した、このタスク専用の状態だけを読み込む。
source "$SHIP_STATE"
test "$(git branch --show-current)" = "$TASK_BRANCH"
test "$(git rev-parse --show-toplevel)" = "$TASK_WORKTREE"
test "$(git -C "$MAIN_ROOT" rev-parse HEAD)" = "$MERGE_SHA"
if [ "$SHIP_PUSH" = no ]; then exit 0; fi
git -C "$MAIN_ROOT" push origin main
RUN_ID=""
for attempt in $(seq 1 24); do
  RUN_ID="$(gh run list --branch main --commit "$MERGE_SHA" --workflow test.yml --event push \
    --json databaseId --jq '.[0].databaseId // empty')" || exit 1
  if [ -n "$RUN_ID" ]; then break; fi
  sleep 5
done
test -n "$RUN_ID"
gh run watch "$RUN_ID" --exit-status
```

CI 失敗時はログを調べ、依頼範囲の不具合は専用 worktree で修正・再検証する。
無断の revert や force push は行わない。

### 8. 後片付け

タスク worktree から次を実行する。状態は worktree 削除前に読み込み、
削除後も同じシェル内でブランチの後片付けまで完了する。

```bash
set -eu
SHIP_STATE="$(git rev-parse --absolute-git-dir)/ship-state"
test -r "$SHIP_STATE"
source "$SHIP_STATE"
test "$(git branch --show-current)" = "$TASK_BRANCH"
test "$(git rev-parse --show-toplevel)" = "$TASK_WORKTREE"
git merge-base --is-ancestor "$TASK_BRANCH" main
UPSTREAM="$(git for-each-ref --format='%(upstream)' "refs/heads/$TASK_BRANCH")"
# 通信失敗や未マージの追加コミットがあれば worktree と再開用の状態を残す。
if [ "$SHIP_PUSH" = yes ]; then
  git fetch --prune origin
  if [ "$UPSTREAM" = "refs/remotes/origin/$TASK_BRANCH" ] && git show-ref --verify --quiet "$UPSTREAM"; then
    git merge-base --is-ancestor "$UPSTREAM" "$MERGE_SHA"
    git push origin --delete "$TASK_BRANCH"
  fi
fi
cd "$MAIN_ROOT"
git worktree remove "$TASK_WORKTREE"
# main へ取り込み済みでも upstream が遅れていると -d が拒否される。
if ! git branch -d "$TASK_BRANCH"; then
  git merge-base --is-ancestor "$TASK_BRANCH" main
  rc=0
  git merge-base --is-ancestor "$TASK_BRANCH" "$UPSTREAM" || rc=$?
  test "$rc" -eq 1
  git branch --unset-upstream "$TASK_BRANCH"
  git branch -d "$TASK_BRANCH"
fi
```

この手順では今回 push して追跡している同名のタスクブランチだけを削除する。
`--no-push` ではリモートに触れない。削除に失敗したら強制せず、残った対象と理由を報告する。

### 9. 報告

マージ SHA と概要、検証、最終レビュー、push・CI、削除したブランチ・worktree、
未実施事項と理由を報告する。
