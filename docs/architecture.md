<!-- -*- gfm -*- -->
# 設定ファイルとデータの保存先

このマシンだけで変更する場合は [環境ごとの設定](../README.md#環境ごとの設定) を参照してください。
共通の設定を変えるときは、まず [loads/inits/](../loads/inits/) から該当するファイルを開きます。

## 変更したい機能から探す

| 変更したいもの | 主な設定ファイル |
|---|---|
| 保存・画面表示・共通キー | [00-core](../loads/inits/00-core.el) · [01-ui](../loads/inits/01-ui.el) · [02-keybindings](../loads/inits/02-keybindings.el) |
| Eglot・C/C++ の編集・タグ検索 | [18-built-in-package](../loads/inits/18-built-in-package.el) · [19-language-modes](../loads/inits/19-language-modes.el) · [31-editing](../loads/inits/31-editing.el) |
| 日本語入力・Org・Markdown | [21-ime](../loads/inits/21-ime.el) · [24-org](../loads/inits/24-org.el) · [25-markdown](../loads/inits/25-markdown.el) |
| 候補の選択・検索・入力補完 | [26-vertico](../loads/inits/26-vertico.el) · [27-consult](../loads/inits/27-consult.el) · [28-corfu](../loads/inits/28-corfu.el) |
| ファイル・移動・Git・Copilot | [30-buffer-file](../loads/inits/30-buffer-file.el) · [32-navigation](../loads/inits/32-navigation.el) · [33-vcs](../loads/inits/33-vcs.el) · [35-copilot](../loads/inits/35-copilot.el) |

機能ごとのキーやフックも各設定ファイルにあります。まとまった処理は [loads/site-elisp/](../loads/site-elisp/) の `my-*.el` に分けています。
たとえば C/C++ の呼び出し階層の取得は [my-lsp-nav.el](../loads/site-elisp/my-lsp-nav.el)、GNU Global の検索は [my-gtags.el](../loads/site-elisp/my-gtags.el) で確認できます。

## 起動シーケンス

1. [early-init.el](../early-init.el) がデータの保存先を用意し、`custom/custom.el` を読み、straight.el を準備します。
2. [init.el](../init.el) が `loads/site-elisp/` をライブラリの検索先に加え、Emacs 同梱の use-package と、straight.el で導入した init-loader を読み込みます。
3. init-loader が `loads/inits/` の設定を番号順に読みます。最後に上書きしたい設定は `loads/inits/99-private.el` に置きます。

設定の読み込みでエラーが出たら `*init log*` を確認してください。`M-x init-loader-show-log` で再表示できます。

## ディレクトリ構成

[custom/](../custom/README.md) には個人設定とスニペット、Markdown の表示用ファイルがあります。
[パッケージ](packages.md)は `loads/straight/` に入り、Git で管理するのは版を記録した `versions/default.el` だけです。

実行中に作られるデータは `var/` に集まります。Git には含まれません。

| 保存先 | 主な内容 |
|---|---|
| `var/state/` | 操作・編集履歴、ブックマーク、プロジェクト一覧、保存したチャット |
| `var/backup/` | バックアップ、復旧用の自動保存ファイル |
| `var/packages/` | tree-sitter 文法、Copilot サーバー、irony-server |
| `var/cache/` | ネイティブコンパイルの結果、URL キャッシュ、Copilot Chat のトークン |
| `var/tmp/` | Emacs の一時ファイル、ローカルファイルの編集ロック |

`var/` と上の 5 ディレクトリは新規作成時に所有者専用（`0700`）になります。既存の権限は変わりません。
ロックは同じ保存先を使う Emacs 同士で有効です。TRAMP では作りません。外部ツールの `TMPDIR` も変更しません。

[キャッシュを消す](../README.md#クリーンアップ) · [変更をテストする](testing.md) · [作業別の規約](../AGENTS.md#作業別に読む資料)
