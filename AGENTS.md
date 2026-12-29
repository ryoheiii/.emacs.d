# AGENTS.md

Linux（WSL を含む）で C/C++、Markdown、Org、日本語編集に使う個人用 Emacs 設定。
全エージェント共通の正本とし、コメント・文書・報告は日本語で書く。
KISS を守り、既存機能を生かして目的に必要な範囲だけ変更する。実装・テスト・文書の重複を避ける。

## 最優先は端末の `emacs -nw`

- 機能強化も tty を優先し、端末で送れるキーを使う。GUI だけを改善して tty を取り残さない。
- GUI 機能は `display-graphic-p` などで分離する。共通設定に画像・アイコンフォント・ピクセル指定・
  マウスを前提とせず、`corfu-terminal` と `xclip` など端末向けの代替を維持する。
- tty に影響し得る変更と GUI 分岐の変更は、未カバーの挙動をテストで固定してから実装し、
  `make test-tty` と `make test-tty-live`（実 pty）を必ず実行する。

## 作業とデータの保護

- 最初に `git status --porcelain` を確認する。[Git 規約](.claude/rules/git-workflow.md) に従い
  **1 タスク = 1 worktree = 1 ブランチ**。メインチェックアウトで実装・ブランチ切替をしない。
  想定外のブランチや差分は上書き・破棄・整形せず停止して報告する。他タスクに触れない。
- main / master へ直接コミットしない。マージは `git merge --no-ff`。無断の履歴改変、
  `git branch -D`、force push を禁止する。マージ済みの自分の worktree・ブランチは同じ作業で片付ける。
- 秘密情報・資格情報・個人情報を出力、記録、コミットしない。発見時は場所と対処方針だけを伝える。
- `var/`、`loads/straight/`、`eln-cache/`、`package.tar.gz` などの生成物を手で編集しない。
  削除は `emacs-setup.sh` を使う。キャッシュだけなら Emacs 終了後に `--clean-cache`
  （`var/cache/` と `var/tmp/`）。履歴・バックアップ・自動保存も消す `--clean` と、
  さらにパッケージも消す `--clean-all` は目的と影響を説明し、事前に承認を得る。
- 不明点は読み取り調査で解消し、結果を左右する未決事項、範囲拡大、未承認の破壊的操作・
  外部公開は確認する。承認済みの範囲では、変更に起因する失敗の修正と再検証まで続ける。

## 作業別に読む資料

| 対象 | 参照先と守ること |
|---|---|
| Elisp | [Elisp 規約](.claude/rules/elisp-conventions.md)。特に固定の `C-t` キーと個人スニペットの実体・リンク両配置を維持 |
| 起動・配置・パス | [構成とパスヘルパー](.claude/rules/codebase-map.md)。`early-init.el` → `init.el` → `loads/inits/NN-name.el` の責務と順序を維持 |
| シェル・Makefile | [エラー処理と ShellCheck](.claude/rules/shell-conventions.md) |
| セットアップ・復旧 | [README](README.md)、[パッケージ管理](docs/packages.md)、`./emacs-setup.sh --help` |
| 検証 | [対象別の検証手順](.claude/rules/verification.md)、[実行条件](docs/testing.md) |
| AI 指示 | 共通スキルの正本は `.claude/skills/`。`.codex/skills` はその symlink。[Codex 固有の案内](.codex/README.md) |

必要な資料と明示されたスキルを使う。計画・外部レビュー・ship を一律に適用しない。
共通規約は参照で共有し、エージェント固有の指示と矛盾する場合は安全側を優先する。

## 完了条件

設定変更は `make test-startup`、セットアップ変更は `make test-setup` と該当する回帰テストを実行する。
`emacs --batch` を直接使うときも必ず `early-init.el` を読み、生成物をルートに残さない。
文書・指示だけなら参照・コマンド・整合性と変更した実行コードを検証する。
`git diff` と `git status --porcelain --ignored` を確認し、今回作った一時ファイルを片付ける。
成功した検証、未検証の理由、残る制約を簡潔に報告する。確認できない結果を成功扱いしない。
