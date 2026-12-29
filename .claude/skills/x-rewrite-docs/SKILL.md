---
name: x-rewrite-docs
description: リポジトリ文書の記載を実装と照合して修正する。ドキュメントの整合性確認・書き直しを依頼されたときに使う。
allowed-tools: Bash, Read, Grep, Glob, Edit, Write, Agent
disable-model-invocation: true
---

対象の記述を実装と照合する。監査だけの依頼なら相違点を報告する。
修正依頼では指定された文書だけを直す。実装側の問題は変更せず報告する。

## 対象と確認先

| 文書 | 確認先 |
|---|---|
| `README.md`、`docs/architecture.md` | 起動設定、実ディレクトリ、パスヘルパー、Makefile、セットアップ |
| `docs/keybindings.md`、`docs/cpp.md` | `loads/inits/` の実バインド・モード設定と `loads/site-elisp/` の処理 |
| `docs/packages.md` | `early-init.el`、`emacs-setup.sh`、`loads/straight/versions/default.el` |
| `docs/testing.md` | `Makefile`、`tests/`、`.github/workflows/` |
| `AGENTS.md`、`.claude/rules/*.md`、`.codex/README.md` | 対応する実装、設定、コマンドと共通規約 |

全体の依頼でも対象は表の範囲に限る。`$ARGUMENTS` または会話で対象を絞れる。
必要な資料だけを読み、重複は正本への参照に置き換える。
更新後にリンク・パス・コマンド・make ターゲットの実在と差分を確認し、修正内容と残る課題を報告する。
文書専用ブランチは `docs/`、コミットは `docs(scope): 要約` を使う。
