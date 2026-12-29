---
paths: ["**/*.el"]
---

# Emacs Lisp 規約

## `use-package`

- 外部パッケージは `loads/inits/` の 20〜35 番台に機能別に宣言する。straight が既定なので
  `:straight t` は省略し、組み込みは必ず `:straight nil`。管理に `package.el` を使わない。
- 設定値は `:custom`、フックは `:hook`、キーは `:bind` にまとめる。
  自前のフック・コマンドと相互参照する定義は、autoload 宣言との重複警告を避けるため
  `:preface` に置く。コンパイル時にも評価されるので、副作用は `:init` に残す。
- GUI 専用宣言は `:if (display-graphic-p)` などで分離し、遅延ロードの `:custom` でも
  表示環境に合わせる。追加・変更時は `tests/my-test-tty.el` の
  `my-test-tty--gui-only-features` と `tests/my-test-tty-live.el` の対応する検査を更新する。

## C/C++ のフック

- 文法があれば `c-ts-mode` / `c++-ts-mode`、なければ `c-mode` / `c++-mode` を使う。
  ts モードは `derived-mode-p` では cc-mode 系だが親フックを実行しない。
  共通フックは4モードに登録し、`tests/my-test-packages.el` の
  `my-test-packages--ts-mode-hook-entries` を更新する。
- cc-mode 内部状態が要る関数は ts モードを先に分岐して避ける。
  `outline-minor-mode` は見出しが取れる ts の2モードだけに登録する。
- 起動時に `c-ts-mode` や `treesit.el` を先読みしない。文法判定は
  `treesit-language-available-p`、`use-package c-ts-mode` には `:no-require t` を使う。

## yasnippet

`yas-snippet-dirs` には直下がモード名のディレクトリを登録する。
モード別のリーフでは読み込めない。両配置を `tests/my-test-deferred.el` で検証する。

| 個人スニペットの配置 | 登録するパス |
|---|---|
| `custom/snippets/<mode>/` に実体 | `custom/snippets` |
| `custom/snippets/snippets` が外部への symlink | リンクだけ。親も登録すると架空モードと二重走査が発生する |

- 混在時はリンクを優先し、実体側を読み込めないことを `display-warning` で通知する。
  壊れたリンクは `file-symlink-p` でも確認し、解決失敗は警告する。
- 追加集は公開シンボル `yasnippet-snippets-dir` を `:init` で事前登録し、初期化の二重走査を避ける。
  全滅時は対話入力で停止しないよう `yas-global-mode` を有効にしない。

## 命名と配置

- 設定ファイルは `NN-name.el` とし、2 桁の番号で読み込み順を制御する。
- 環境固有設定には `linux-`、`nw-` のプレフィックスを使う。
- 見出しは [GNU Emacs のコメント規約](https://www.gnu.org/software/emacs/manual/html_node/elisp/Comment-Tips.html) に合わせ、
  大見出しを `;;;`、その小見出しを `;;;;` とする。機能のまとまりを短い日本語で示し、
  小さなファイルでは不要な階層を作らない。理由・条件・参照元の説明は `;;`、
  短い行末補足は `;` とする。
  標準のファイルヘッダ、`Commentary:`、`Code:`、末尾の形式は維持する。
- 自動生成ファイルをリポジトリルート直下へ置かない。
- 履歴、バックアップ、データベースには定義済みのパスヘルパーを使う。

## 【不変条件】タグナビゲーション

次の C/C++ タグナビゲーション用キーバインドは固定であり、変更してはならない。

| キーバインド | 機能 |
|---|---|
| `C-t d` / `C-t C-d` | 関数の定義場所の検索 (`my/gtags-find-definition`) |
| `C-t u` / `C-t C-u` | 使用箇所の検索 (`my/gtags-find-references`) |
| `C-t v` / `C-t C-v` | 変数の使用箇所の検索 (`my/gtags-find-symbol`) |
| `C-t f` / `C-t C-f` | ファイル検索 (`my/gtags-find-file`) |
| `C-t p` / `C-t C-p` | `xref-go-back` |
| `C-t n` / `C-t C-n` | `xref-go-forward` |

注意事項:

- バックエンドを変更する場合も、上記キーバインドを維持する。
- `C-t` プレフィックスは C/C++ タグナビゲーション・読解補助用に予約する。
- `update-gtags` 関数は手動タグ更新用として維持する。
- 追加キー `C-t c/e/t/o/s/l`（`C-` 付きも同じ。`my/lsp-find-*`、`my/eglot-inlay-hints-toggle`）は
  固定表の対象外だが、`tests/my-test-keybindings.el` の `my-test-keybindings--ct-extra-bindings`
  で固定する。変更する場合はテストと `docs/keybindings.md` を同時に更新する。
  `C-t C-h`（`C-h` は DEL へ変換）と `C-t C-i`（tty では TAB）は使えない。
