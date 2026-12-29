# Git ワークフロー

## 作業開始

1. `git status --porcelain`、`git worktree list`、`git branch -vv` で差分と作業場所を確認する。
   今回の継続ならタスク用 worktree と既存の差分を保つ。出所不明の変更は stash せず停止して報告する。
2. 新規タスクは `git fetch origin` で基点を確認し、
   `git worktree add <専用パス> -b <ブランチ> origin/main` で分離する。
   取得できなければ最新扱いせず、影響を報告する。別タスクでは worktree を再利用しない。
3. ブランチ名は `feat/`、`fix/`、`refactor/`、`chore/`、`docs/` に英小文字とハイフンの説明を続ける。
   Issue 番号があれば `fix/1234-login-timeout` のように入れる。作業中にブランチを切り替えない。

## コミットとマージ

- 日本語の Conventional Commits を使う。例は `fix(tty): 端末で補完候補を表示する`。
  種別は `feat`、`fix`、`refactor`、`docs`、`style`、`test`、`chore`、`ci`。
  scope は対象が明確なときに付け、`Co-Authored-By` は付けない。
- 論理単位でコミットし、整形・自動生成とロジック変更を分ける。マージ前に履歴を確認し、
  明示指示のない rebase・fixup・squash は行わない。
- PR には目的、変更内容、互換性、検証結果、レビュー観点を書く。
- マージは自分が管理するクリーンな main のチェックアウトで `git merge --no-ff` を使う。
  メッセージは `Merge branch '<ブランチ名>'` に変更概要を添える。
  他セッションが main を使用中なら操作を止めて報告する。push は依頼された範囲に限る。

## マージ後の後片付け

手動でも `x-ship` でも、今回のタスクだけを同じ作業中に片付ける。

1. ブランチ・worktree・マージ SHA を記録し、`git merge-base --is-ancestor <ブランチ> main` で確認する。
2. worktree を退出し、`git worktree remove <専用パス>`、`git branch -d <ブランチ>` を実行する。
   upstream の判定だけが原因で拒否された場合に限り、マージ確認済みの対象へ
   `git branch --unset-upstream <ブランチ>` を使い `-d` を再試行する。それ以外の拒否は原因を報告する。
3. 今回 push したタスクブランチが残っている場合だけ `git push origin --delete <ブランチ>` で削除する。
4. `git branch --merged main`、`git worktree list`、`git branch -vv`、`git status --porcelain` で確認し、
   削除したブランチと worktree を報告する。未マージの作業や他タスクの管理情報を削除しない。
