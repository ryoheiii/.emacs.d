---
paths: ["**/*.el", "**/*.sh", "Makefile", "tests/**", ".github/workflows/**"]
---

# 検証手順

[実行条件と全ターゲット](../../docs/testing.md) を確認し、変更に対応する検証を選ぶ。
同じ状態の成功結果は再利用する。文書・指示だけならパス・コマンド・内容と、変更した実行例を検査する。

## 変更前

Emacs 設定は `emacs --version`、`make --version`、straight の状態を確認し、`make test-startup` で
変更前の起動を確かめる。worktree にパッケージがなければ `STRAIGHT_DIR` と共有キャッシュの注意を確認する。
必要なツールの不足や既存の失敗は原因・影響を報告し、全パッケージの復元を自動で始めない。

## 変更後

| 対象 | 実行する検査 |
|---|---|
| 設定全般 | `make test-startup`、構文・byte compile は `make lint` |
| 端末、表示、キー、補完、クリップボード、GUI 分岐 | `make test-tty` と `make test-tty-live` |
| パス・バックアップ | `make test-unit` |
| 固定キー | `make test-keybinding` |
| C/C++、Eglot、タグ検索、tree-sitter、irony | `make test-cpp-config` |
| 遅延ロード、グローバルモード、フック | `make test-deferred`、`make test-invariants` |
| セットアップ | `make test-setup` |
| テスト・計測・lint の基盤 | `make test-guards` |

広範な変更は `make test` でまとめて検証できる。終了コード・標準エラー・警告と skip の理由を確認する。
`test-tty-live` は Linux の `script` と `timeout` が必要。実行できない検査は理由と代替確認を伝える。

直接調査では `eln-cache/` の誤生成を避け、対象のチェックアウトで次のように起動する。
`PROBE` に調査用 Elisp のパスを設定しておく。

```sh
emacs --batch --eval '(setq user-emacs-directory (file-name-as-directory default-directory))' \
  -l early-init.el -l init.el -l "$PROBE"
```

`straight-rebuild-all` はパッケージ状態が影響する場合のみ目的・影響を確認して実施する。
`make straight-thaw` は CI 専用。`make clean-test` はテスト用の byte compile 生成物だけを削除する。
