# Codex 向け案内

共通の指示は [AGENTS.md](../AGENTS.md)。Codex 固有の規約のコピーを作らない。

## スキル

`.codex/skills` は [共通スキル](../.claude/skills/) への symlink。編集はリンク先の正本だけで行う。
Codex CLI では `$x-deep-plan` のように指定する。見つからなければリンク先の `SKILL.md` を読む。
`codex debug prompt-input` で実際に検出された名前を確認できる。出力には環境情報が含まれるため共有しない。

| 用途 | スキル |
|---|---|
| 設計判断を伴う計画 | `x-deep-plan` |
| 計画・実装の外部レビュー | `x-codex-review-plan`、`x-codex-review-impl` |
| 検証、最終レビュー、マージ、push、CI、後片付け | `x-ship` |
| 文書と実装の照合 | `x-rewrite-docs` |
| Claude Code の権限を広げず設定を整理 | `x-tidy-settings` |

共通スキルと `.codex/` は依頼範囲で編集する。レビューの記録先は `.claude/review-state/`。
Claude Code 固有の設定は明示的な変更依頼がある場合だけ扱う。

## 権限

信頼済みチェックアウトでは [共有設定](config.toml) の `approval_policy = "never"` と
`sandbox_mode = "danger-full-access"` により、承認プロンプトとサンドボックス保護が無効になる。
第三者が信頼した環境や `.codex/` 自体への書き込みも対象。両値はユーザーの明示依頼がある場合だけ変更する。
個人の trust・書き込み先・モデルはリポジトリ外の `~/.codex/config.toml` で管理する。
