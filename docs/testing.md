<!-- -*- gfm -*- -->
# 設定をテストする

起動だけなら `make test-startup`、端末での操作も含めて一通り確認するなら `make test` を使います。
以下はリポジトリのルートで実行します。

## 実行前の準備

テストは既定でこのチェックアウトの `loads/straight/` を使います。**同じ場所を使う Emacs は終了してください。**
起動したまま試すときや別の Emacs で試すときは、専用の保存先を指定します。

```sh
export STRAIGHT_DIR="$HOME/.cache/emacs-test/31.1/straight"
make test-startup
```

この設定は同じシェルで有効です。普段の保存先に戻すには `unset STRAIGHT_DIR` を実行します。
保存先の末尾は `straight` にします。初回は lockfile をコピーしてパッケージを取得するため、ネット接続と時間が必要です。
別の版では `EMACS` に実行ファイルのパスを指定し、保存先も版ごとに分けます。

Emacs のテストは Git で追跡中のファイルを、未コミットの変更も含めて一時ディレクトリに複製します。
新規ファイルは先に `git add` してください。`custom/custom.el`、`loads/inits/99-private.el`、`var/` は含まれません。
Copilot は Node.js の有無で切り替わります。

全体の実行には Linux、Emacs 31.1 以上、Git、GNU Make、ShellCheck（CI は 0.11.0）、Python 3.9 以上、`script`、`timeout`、`getent`、`jq`、`unzip`、`sha256sum`、`flock` を使います。
プロセスの終了処理の検査には `/proc`、subreaper、pidfd が必要です。

## ターゲット一覧

`make test` は `test-shell` と `test-emacs` を実行します。個別に試すには、下の名前の前に `make` を付けます。

| 確認したいこと | 実行するテスト |
|---|---|
| シェルと Elisp の構文・コンパイル警告 | `lint`（`lint-sh` と `lint-el`） |
| セットアップとテスト自体の異常検出 | `test-setup`、`test-guards` |
| 起動・設定の読み込み・警告 | `test-startup` |
| 保存先・データ保全・Linux 固有の設定 | `test-unit`、`test-platform` |
| キー割り当て・操作ガイド | `test-keybinding` |
| 遅延読み込み・フック・モード | `test-deferred`、`test-invariants` |
| 大量の候補やバッファがあるときの補完 | `test-completion-stress` |
| 端末用の設定と実際の操作 | `test-tty`、`test-tty-live` |
| C/C++ の設定・タグ検索・大きなソースの編集 | `test-cpp-config`、`test-cpp-live` |
| 編集・外部ツール・保守コマンドの失敗時の挙動 | `test-audit`、`test-audit-shell` |

`test-setup` は専用の HOME で `sudo` や `apt`、ダウンロードを模擬します。実際の OS へのインストールは行いません。

次の検査や作業は **`make test` の対象外**です。

- `make check-lockfile` は `STRAIGHT_DIR` にあるリポジトリの版を照合します。CI 専用の `straight-thaw` は版を変更してから照合します。
- `make clean-test` は `tests/` 配下のバイトコンパイル結果を削除します。
- [GUI](#gui)、[巨大ファイル](#大規模-c-の実操作)、[起動時間](#起動コストの計測)は必要なときに個別に試します。

## 端末での操作

`make test-tty` は画面を開かずに設定を検査します。`make test-tty-live` は擬似端末で `emacs -nw` を起動し、編集・補完・検索・保存と再起動後の復元まで試します。
1 プロセスの制限は 180 秒です。初回は先に `make test-startup` でビルドを済ませてください。

既定は `xterm-256color` の 120 列 × 40 行です。狭い端末でも確認できます。

```sh
make test-tty-live MY_TTY_LIVE_TERM=screen-256color MY_TTY_LIVE_COLUMNS=80 MY_TTY_LIVE_ROWS=24
```

## C/C++ の文法を切り替える

普段の tree-sitter 文法は引き継がれません。次の順で、文法なしの cc-mode と、文法ありの ts モードを両方試せます。
文法の導入には tree-sitter 対応の Emacs、Git、C コンパイラとネット接続が必要です。

```sh
make test-cpp-config test-cpp-live TEST_TREESIT_EXPECT=without
grammars="$HOME/.cache/emacs-test/31.1/grammars"
make install-test-grammars TEST_TREESIT_DIR="$grammars"
make test-cpp-config test-cpp-live TEST_TREESIT_EXPECT=with TEST_TREESIT_DIR="$grammars"
```

### 大規模 C の実操作

`make test-cpp-live` は 10 万行超の C ソースと別の 32 バッファを開き、編集・検索・補完・保存を確認します。
GNU Global があれば実際の GTAGS で検索し、なければその部分を省きます。規模は `MY_CPP_LIVE_PROJECT_LINES` で変えられます。

単一の巨大ファイルは `make test-large-file-live` で検査します。既定は 500 万行、仮想メモリ上限は 6 GiB です。
小さく試すには `MY_LARGE_FILE_LINES=100000` を付けます。詳しい計測条件は [単一ファイル](../tests/performance/run-single-live.py) と [clangd 連携](../tests/performance/run-lsp-live.py) の各スクリプトで `--help` を参照してください。

## GUI

**テスト中にクリップボードを書き換えます。** GUI 対応の Emacs と Xvfb を用意し、`make test-startup` の後に `xvfb-run -a make test-gui` で画面を分離してください。
起動・補完・日本語の操作案内・Git メニューを試し、GTK の警告も検出します。
画面を目視するときは、[撮影例](eval/27-gui-help/README.md)のように `MY_TEST_GUI_CAPTURE_DIR` にリポジトリ外の絶対パスを指定します。

## 起動コストの計測

同じ環境で現在の設定と `emacs -Q -nw` を 15 回ずつ測り、中央値とばらつきを比較します。

```sh
tests/my-bench-run.sh now 15 var/cache/bench/out
tests/my-bench-run.sh bare 15 var/cache/bench/out
tests/my-bench-summarize.sh var/cache/bench/out
```

## CI と手動確認

[GitHub Actions](../.github/workflows/test.yml) ではシェル、Emacs 31.1、開発版の 3 ジョブを並行して実行します。開発版の失敗は CI 全体の合否に影響しません。
実際の端末が送るキー、OS の日本語入力、認証を伴う Copilot の応答は利用環境で確認してください。
