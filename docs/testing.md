<!-- -*- gfm -*- -->
# テスト

設定変更で既存の動作が壊れていないかを確認する。「ターゲット」は `make` に渡す検証メニューの名前。
以下のコマンドは、検証したいチェックアウトのルートで実行する。

```sh
make test           # フルスイート。lint から test-platform までを順に実行し、最初の失敗で止まる
make test-startup   # 起動確認だけ
```

変更範囲ごとに選ぶターゲットは [検証手順](../.claude/rules/verification.md) を参照する。
表示・キー・補完・端末初期化に触れたときは `make test-tty` と `make test-tty-live` も実行する。

## 必要なツール

- `make lint`: `shellcheck`（CI と同じ 0.11.0）
- `make test-setup`: `python3`、`jq`、`unzip`、`sha256sum`、`flock`
- `make test-audit-shell`: Linux の `/proc`・subreaper と、pidfd に対応した Python 3.9 以上
- `make check-lockfile`: `python3`
- `make test-cpp-config` の実通信タイムアウト検査: `python3`（無ければその検査だけ skip）
- `make test-tty-live`、`make test-cpp-live`、`make test-large-file-live`: Linux、`script`（util-linux）、`timeout`
- `make test-gui`: GUI 対応 Emacs、`timeout`、X11 の `DISPLAY`

`make test` を通しで実行できるのは Linux だけ。macOS では標準の bash 3.2 に `mapfile` が無く `lint` で止まるため、
`make SHELL=<bash 4 以上のパス> <ターゲット>` の形で、Linux を必要としない batch ターゲットを個別に実行する。

## 実行環境

- Emacs を起動するターゲット（`test-audit-shell` を除く）は、Git 追跡ファイルを作業ツリーの内容のまま（未コミットの変更も含めて）
  一時ディレクトリへ複製し、そこで実行する。未追跡のファイルは複製されず、`lint-sh` も Git 追跡中のシェルスクリプトだけを検査する。
  そのため新規ファイルは `git add` するまでテストから見えず、`custom/custom.el`、`loads/inits/99-private.el`、`var/` 配下も読み込まれない。
- `custom/custom.el` を読まないため、`my/copilot-enabled` は既定の `auto` で検証される（Node.js があれば Copilot 関連を読み込む）。
- `var/` を複製しないため tree-sitter 文法は「未導入」として扱われ、ts モードの検査は skip される。文法ありで検証するときは
  `make install-test-grammars TEST_TREESIT_DIR=<文法ディレクトリ>` で文法を用意してから
  `make test-cpp-config TEST_TREESIT_EXPECT=with TEST_TREESIT_DIR=<文法ディレクトリ>` を実行する。
  `TEST_TREESIT_EXPECT` の既定は `auto` で、`with` / `without` は文法の有無を固定する。
- worktree にはパッケージの実体（`loads/straight/repos/` と `build/`）が無いため、
  `make test STRAIGHT_DIR=$HOME/.emacs.d/loads/straight` のように `STRAIGHT_DIR` で実体を指す。
  `STRAIGHT_DIR` は末尾が `straight` のディレクトリでなければならない。
  新規の検証先では初回にリポジトリの lockfile をコピーする。既存の lockfile は上書きしない。
- 別ビルドの Emacs で検証するときは `EMACS=<emacs のパス>` を渡す。
- `test-setup`、`test-guards`、`test-audit-shell` は隔離した HOME で動き、`sudo`・`apt`・通信をスタブに置き換えるため実環境を変更しない。

## ターゲット一覧

### `make test` が順に実行するターゲット

| ターゲット | 検証内容 |
|---|---|
| `make lint` | `lint-sh`（shellcheck）と `lint-el`（Elisp の構文と byte compile。警告も失敗） |
| `make test-unit` | `early-init.el` のパスヘルパー、保存先とデータ保全、自動保存先の作成、端末専用ビルドの load-path キャッシュ |
| `make test-startup` | フル起動、init-loader のエラーログ、起動時の警告 |
| `make test-keybinding` | 基本操作・ウィンドウ操作・IME と `C-h` 変換、操作ガイド・検索の文脈と中止、日本語説明の標準キー網羅・補完・ヘルプ・Git メニュー、`C-t`、折りたたみ、`C-z` のタブ操作、パッケージ固有のキーマップ |
| `make test-cpp-config` | C/C++ のスタイル、eglot 起動条件、検索経路、cc-mode と ts モードの切替、irony ゲート、読解補助。`clangd`、GNU Global、tree-sitter 文法が無い環境では、それを使う検査を skip する |
| `make test-deferred` | `:defer` 付きパッケージの遅延ロード後の設定と、グローバルモードの有効化 |
| `make test-completion-stress` | 多数・大容量バッファでの実補完候補、候補数が 3000 件をまたぐときの Flx 採点、Copilot 自動起動の送信上限と編集中の増加、端末補完のコンパイル警告 |
| `make test-invariants` | グローバルモードのフック登録、feature のロード状態、ts モードと cc-mode のフック登録の一致、組み込みパッケージの固定 |
| `make test-tty` | 対話画面を開かない batch 実行で、端末向け設定が読み込まれる条件を検証 |
| `make test-tty-live` | 擬似端末（pty）で実際に `emacs -nw` を起動し、モードライン、端末初期化、`C-t`、操作検索・日本語のキー案内とヘルプ・80 桁の Git・Copilot Chat 下位メニューの表示幅・列揃えと退出後のキー、自動補完の起動待ち、補完ポップアップを検証。clangd があれば同じ表示範囲での `C-t C-l` の繰り返しも検証 |
| `make test-cpp-live` | 実 `emacs -nw` で 10 万行超の C ソースと多数のバッファを操作し、編集・undo・検索・補完・保存後の再起動、実 GNU Global の候補・参照・固定キーを検証 |
| `make test-setup` | 隔離した HOME での `emacs-setup.sh`（引数、ダウンロードの原子性、パッケージ復元、clangd の導入と削除） |
| `make test-guards` | テスト基盤と lint が、失敗を成功と誤判定しないことを故障注入で検査 |
| `make test-audit` | 編集・補完・ユーティリティの入力境界とデータ保全 |
| `make test-audit-shell` | セットアップ・ベンチ・lockfile 照合、負荷計測ドライバーの完走判定、レビュー・マージ手順の失敗時の動作 |
| `make test-platform` | 実 OS の入力メソッド分岐、生成物パス、PATH 区切り文字 |

### 個別に実行するターゲット

| ターゲット | 内容 |
|---|---|
| `make test-gui` | Linux の実 GUI 起動・補完・クリップボード、日本語の操作案内、ヘルプのリンクと戻る操作、Git メニュー終了後の通常入力 |
| `make test-large-file-live` | 単一巨大ファイルの入力・補完・保存・再起動後の全文一致。規模は `MY_LARGE_FILE_LINES` で指定 |
| `make check-lockfile` | 導入済み repo と lockfile の照合。照合先は `STRAIGHT_DIR`、導入しないことがある repo は `LOCK_ALLOW_MISSING` で指定する（[パッケージ管理](packages.md#更新と-lockfile)） |
| `make install-test-grammars` | `TEST_TREESIT_DIR` に固定タグの C/C++ 文法を導入 |
| `make clean-test` | `tests/` 配下の byte compile 生成物を削除 |
| `make straight-thaw` | CI 専用（`CI=true`）。lockfile のリビジョンを適用し、照合まで実行 |

## `test-tty-live` の注意

`my-test-editing-live.el` も同じ実起動から読み込み、ファイル・範囲編集・複数カーソル・
画面とタブ・C/C++ の折りたたみと Imenu-list・Dired・コンパイルエラーへの移動・Markdown／Org を操作する。
Imenu-list を閉じた後のモードラインと、範囲を絞った Markdown の HTML 出力・原稿の全文保持も検査する。
変換には Pandoc を使い、未導入時は `cat` で同じ出力処理を通す。
検索履歴・最近のファイル・カーソル位置は別プロセスでの復元まで確認する。
外部変更の自動反映と未保存編集の保持、100 万文字の単一行への so-long 適用も検査する。
`my-test-plugins-live.el` はスニペット、Undo ツリー、名前変更、表示切替、文書挿入、
構文着色と利用可能な Migemo／辞書コマンドを実行する。
`my-test-project-tools-live.el` は実 Git と検索コマンドを使い、Magit・diff-hl・Consult・Embark を検査する。
保存時と再起動時のそれぞれで完走を記録し、途中で終了した場合は終了コードが 0 でも失敗とする。
未知の warning に加え、`*Messages*` にだけ記録される非同期プロセス／タイマーエラーも失敗とする。

- `STRAIGHT_DIR` で日常使いのキャッシュを指定した場合は、そのキャッシュを使う Emacs を起動したまま実行しない。
  起動中の Emacs を残したい場合や別バージョンで検証する場合は、専用の `straight` ディレクトリを指定する。
  既存キャッシュを複製するときは、`build/` 内のリンクが元の `repos/` を指していないことも確認する。
- コールドキャッシュ（未ビルド）のときは、先に `make test-startup` などの batch 系ターゲットでビルドを済ませる。
  `test-tty-live` は 1 プロセスを 180 秒で打ち切るため、ビルドが間に合わないと失敗する。

端末種別と幅を変える場合は次のように指定する。既定は `xterm-256color`、120 列×40 行。
端末初期化の検査は `xterm-256color` と `screen-256color` に対応する。

```sh
LC_ALL=C.UTF-8 make test-tty-live STRAIGHT_DIR=<専用の straight> \
  MY_TTY_LIVE_TERM=screen-256color MY_TTY_LIVE_COLUMNS=80 MY_TTY_LIVE_ROWS=24
```

### 大規模 C の実操作

`test-cpp-live` は通常の `make test` に含まれ、10 万行超の C ソースと 32 個の別バッファを開く。
編集・検索・補完・コメント後の idle 更新・保存と再起動後の内容一致を確認する。
GNU Global があれば実データベースで候補の再利用、参照検索、`C-t d/u/v/f/p/n` も検査する。
未導入時はこの検索部分だけ skip する。文法レーンは `TEST_TREESIT_EXPECT=with` / `without` で指定し、
`with` には `TEST_TREESIT_DIR=<C/C++ 文法ディレクトリ>` も渡す。ts モードでは実 parser を必須とする。

次の負荷計測は `make test` に含めない。`/proc`・subreaper と Python 3.9 以上の `os.pidfd_open`／
`signal.pidfd_send_signal` が使える Linux で実行する。導入済みの専用 straight キャッシュを使い、
ログ・生成ファイル・JSON は作業ツリー外へ保存する。結果は CPU 時間と単調時計を区別し、
固定ミリ秒を合否条件にしない。未追跡の設定・テストは複製されないため、先に `git add` する。

#### 10 万行の単一ファイル

マクロ・1 万関数・既存コメントを混ぜた C ファイルを、cc-mode と c-ts-mode で操作する。
先頭・中央・末尾の文字入力、行／ブロックコメント、Undo、補完を各 3 回実行し、
再描画・idle・保存・再起動後の全文一致を確認する。

```sh
python3 tests/performance/run-single-live.py \
  --straight-dir /tmp/emacs-test/straight \
  --grammar-dir /tmp/emacs-test/grammars \
  --output-dir /tmp/emacs-test/single-results
```

文法なしだけなら `--mode c-mode` を指定し、`--grammar-dir` を省く。
`--output-dir` は作業ツリー外の未使用ディレクトリを指定する。既存の結果は上書きしない。
各起動は 300 秒、各モードの書込・再読込は単調時計で合計 660 秒、仮想メモリは 6 GiB に制限する。
各モードのログ・JSON と `summary.json` を出力する。保存／再読込両方の完走、
警告・非同期エラー・Imenu 時間切れの不在を必須とし、終了コード 0 だけでは成功と判定しない。

#### 多数ファイルのプロジェクト

```sh
make test-cpp-live STRAIGHT_DIR=/tmp/emacs-test/straight \
  MY_CPP_LIVE_PROJECT_LINES=5000000 MY_CPP_LIVE_TIMEOUT=900
# 1000 万行は MY_CPP_LIVE_PROJECT_LINES=10000000
```

1 回の起動につき 900 秒で、保存と再読込のため 2 回起動する。
生成・索引作成に数百 MB 以上のメモリと一時領域を使う。`CPP_LIVE` 行の CPU 時間は
Emacs 自身の値で、GNU Global 等の子プロセスは含まない。

単一の巨大ファイルを調べる場合は、`make test-large-file-live` に
`MY_LARGE_FILE_LINES=5000000` または `10000000` を指定する。
既定の仮想メモリ上限は 6 GiB（`MY_LARGE_FILE_MEMORY_KIB`）、1 起動は 900 秒。
文法ありでも `treesit-max-buffer-size` を超えたファイルは cc-mode で検査する。

#### 実 clangd との連携

Linux の `/proc`、Python 3、clang/clangd、git、`script`、`timeout`、`stty` が必要。
全ソースにコンパイル DB を生成し、実 `emacs -nw` で補完・Imenu・別ファイルの定義／参照・
workspace symbol・未保存編集・保存・Eglot 終了処理を検査する。外部サービスへは接続しない。

```sh
python3 tests/performance/run-lsp-live.py \
  --repo "$PWD" --straight /tmp/emacs-test/straight \
  --emacs "$(command -v emacs)" \
  --output-root /tmp/emacs-test/lsp-results --lines 100000
```

`--lines` は 100000〜10000000。`--output-root` は作業ツリー外の未使用ディレクトリを指定する。
clangd は 1 ワーカー、各プロセスは仮想メモリ 6 GiB、全体は 300 秒で制限する。
生成ファイル・DB・ログを出力先へ残し、`metrics.json` に Emacs と clangd の CPU/RSS、
起動から終了までの単調時計を別々に記録する。RSS は `/proc` の定期観測値。
完走マーカーと終了後の警告・非同期エラー検査を必須にする。全背景索引の完了は保証しない。

## GUI・他 OS

- `make test-gui` はクリップボードへ固定文字列を書き込むため、日常のディスプレイと分離して実行する。
  専用の straight を `make test-startup STRAIGHT_DIR=<専用の straight>` で準備してから、
  `xvfb-run -a make test-gui STRAIGHT_DIR=<専用の straight>` を実行する（`xvfb-run` が `DISPLAY` を用意する）。
  `GTK_IM_MODULE` が未指定の場合は GTK 標準の `gtk-im-context-simple` を使い、外部の入力メソッドを必要としない。
  GTK などが標準エラーに出す警告も失敗とする。
- 日本語の視認性を確認するときは、`MY_TEST_GUI_CAPTURE_DIR` にリポジトリ外の絶対パスを指定する。
  撮影時だけ `python3` と Pillow の `ImageGrab`（X11 対応）が必要になる。指定しない通常の検証には不要。
  100列×35行のフレームで which-key、M-x、キー説明、キー一覧、モード一覧、Git 入口の6枚を保存する。
  画像の比較は自動化せず、原寸で欠字・重なり・読めない切詰めがないことを確認する。

  ```sh
  MY_TEST_GUI_CAPTURE_DIR="$(mktemp -d /tmp/emacs-gui-capture.XXXXXX)" \
    xvfb-run -a -s '-screen 0 1440x1000x24 -nolisten tcp' \
    make test-gui STRAIGHT_DIR=<専用の straight>
  ```

  実施例と結果は [Issue #27 の検証記録](eval/27-gui-help/README.md) を参照する。
- macOS / Windows の batch 起動は `.github/workflows/platform.yml` が検証する。このワークフローは手動実行のほか、起動経路を変更する PR で動く。

## 起動コストの計測

```sh
tests/my-bench-run.sh now  15 var/cache/bench/out    # 現行設定を 15 有効試行（ウォームアップ 3 回は破棄）
tests/my-bench-run.sh bare 15 var/cache/bench/out    # emacs -Q -nw の下限
tests/my-bench-summarize.sh var/cache/bench/out      # 中央値と IQR で集計
```

計測は専用の worktree で行う。変更前後を比べるときは `BENCH_REPO_ROOT=<比較する checkout>` で対象を切り替え、
両方の計測で同じ `EMACS` と `STRAIGHT_DIR` を使う。出力先の `var/cache/bench/` は gitignored。
完走時に作られる `*-manifest.tsv` が集計対象を確定するため、ログだけを抜き出して混ぜない。

## CI

GitHub Actions は push と PR で、Emacs 31.1 の安定版と開発途中の snapshot 版を別々に検証する。
snapshot 版は次の Emacs で起きそうな問題を早めに見つけるための検証で、失敗しても CI 全体を失敗にはしない。
C/C++ の設定と実端末操作は、文法なし・文法ありの両方で検査する。
`make test-cpp-config` は PATH 上に clangd があれば実際に起動する。各ツールの導入と無いときの挙動は
README の [外部ツール](../README.md#外部ツール) を参照する。

保存先の回帰検査では `test-audit` が Copilot のインストール先（npm 起動はスタブ）と、
native-comp 対応ビルドで同期・非同期コンパイルの出力先を確認する。
`test-audit-shell` は `--clean-cache` が履歴・導入物・リンク先を保全することも確認する。

## 検証範囲

実端末テストは pty 上の Emacs コマンドループへキーイベントを投入する。
物理キーボードから端末エミュレーターまでの全入力経路や、すべての操作順序を網羅するものではない。
合成 C の負荷試験も、実プロジェクトの全マクロ・巨大ヘッダ・長期連続利用の代用にはならない。

認証付き Copilot／Chat、Mozc の実変換、実デスクトップのクリップボード共有、SSH／tmux、
irony-server、TRAMP の実通信は自動検証の対象外。GUI のクリップボードは隔離ディスプレイで検査する。
Copilot の境界検査と一部のタグ UI は通知や検索結果をスタブに置き換え、実通信の検査と区別する。
パッケージ更新時には、内部関数へ依存する Eglot・breadcrumb・diff-hl 等の回帰も再実行する。
