<!-- -*- gfm -*- -->
# 端末で使う Emacs 設定

Linux・WSL の **Emacs 31.1 以上**で、C/C++ のコードを読み書きし、日本語で Markdown や Org を編集するための設定です。

[よく使う操作](#よく使う操作) · [キー一覧](docs/keybindings.md) · [C/C++ の検索と補完](docs/cpp.md) · [環境ごとの設定](#環境ごとの設定)

## 初めて起動する

既存の設定を退避してから、このリポジトリを `~/.emacs.d` にクローンします。
初回はパッケージの取得に GitHub と GitLab を使います。端末で子フレームが使えない場合は Codeberg にも接続します。

| 今の環境 | 次にすること |
|---|---|
| ネットワークに制限がある | 起動前に[別のマシンからパッケージを移す](docs/packages.md#アーカイブと復元) |
| Emacs と Git がある | `emacs -nw` で起動する。必要に応じて[外部ツール](#外部ツール)を追加する |
| Emacs も導入したい | 下の手順で `~/.local` にインストールする |

### Debian と Ubuntu での導入

`--setup` には `sudo` と `apt` が必要です。GitHub から Linux x86_64 用の clangd を取得するため、ほかの CPU ではここで止まります。
端末専用のビルドにする場合は、`--setup` と `--install 31.1` の両方に `--gui no` を付けます。

`~/.local/bin` は `--setup` 中の clangd の確認にも使います。下の `export` はシェルの起動設定にも追加してください。

```sh
cd ~/.emacs.d
export PATH="$HOME/.local/bin:$PATH"
./emacs-setup.sh --setup
./emacs-setup.sh --install 31.1
emacs -nw
```

## よく使う操作

**操作に迷ったら `C-c h s`** を押し、「保存」「検索」などと入力します。`C-n` / `C-p` で選び、`RET`（Enter）で実行、`C-g` で中止します。
`C-` は Ctrl、`M-` は Alt です。`C-h` はバックスペースです。ヘルプは `M-?` で開きます。

| したいこと | キー |
|---|---|
| ファイルを開く／保存する／Emacs を終了する | `C-x C-f` / `C-x C-s` / `C-x C-c` |
| 今のファイルを検索する／行番号に移動する | `C-s` / `M-g l` |
| プロジェクト内を検索する／Git の状態を見る | `C-x g` / `C-x G` |
| C/C++ の定義を読む／参照を探す／元に戻る | `C-t C-d` / `C-t C-u` / `C-t C-p`（[初回の準備](docs/cpp.md#タグナビゲーション)） |
| スニペットを選んで挿入する | `C-c y`（[補完中の TAB の使い方](docs/keybindings.md#補完とスニペット)） |
| Markdown をプレビューする／HTML に出力する | `C-c C-c p` / `C-c C-c e` |

**自動保存では元のファイルが更新されます。** 30 秒間操作がないときや、すべてのフレームからフォーカスが外れたときに、`auto-save-visited-mode` の対象ファイルを保存します。
手動保存では行末の空白を削除します。Markdown、パッチ、C++ の生文字列内、無変換で開いたファイルは例外です。編集履歴は再起動後も `C-x u` でたどれます。

### 端末での制約

- 日本語入力は端末側の IME か `M-x toggle-input-method`（Mozc）を使います。
- `C-z` はタブ操作、一時停止は `C-x C-z` です。
- X11 のクリップボードと共有するには、`DISPLAY` が使える環境で `sudo apt install xclip` を実行します。

| キーが端末から送れないとき | 代わりの操作 |
|---|---|
| `C-,` で選択範囲を広げる | `M-x er/expand-region` |
| `C-.` で行番号に移動する | `M-g l` |
| `C-c C-/` でスペルを直す | `M-x flyspell-correct-wrapper` |

## 環境ごとの設定

次のファイルは Git の管理外です。設定を変更したら Emacs を再起動してください。

| 変更したいもの | 書く場所 |
|---|---|
| 起動時の機能の切り替え、`M-x customize` の保存先 | `custom/custom.el`（共通設定より先に読み込み） |
| 共通設定の上書き | `loads/inits/99-private.el`（最後に読み込み） |
| 個人用のスニペット | `custom/snippets/` に直接置くか、[外部フォルダーへのリンク](custom/README.md#snippets)を使う |

### 外部ツール

Emacs が導入済みなら、[導入手順](#debian-と-ubuntu-での導入)の `--setup` までを実行します。

- **C/C++ の補完と検索**には clangd と GNU Global を使います。[構文解析用の文法](docs/cpp.md#文法の導入と-cc-mode-への固定)は Emacs の導入後に追加できます。
- **日本語**の入力には Mozc、ローマ字での検索には cmigemo を使います。辞書が `/usr/share/cmigemo/utf-8/migemo-dict` 以外にある場合は `99-private.el` で `migemo-dictionary` を指定します。
- **検索と文書編集**には ripgrep、Hunspell、Aspell、Pandoc を使います。Markdown の HTML 出力では、別途 [mdh](https://github.com/ryoheiii/markdown-to-html) があれば優先します。

GUI で Fcitx を使わないのに GTK の `g_dbus_proxy_new` 警告が出る場合は、`GTK_IM_MODULE=gtk-im-context-simple emacs` で起動してください。

### Copilot の有効と無効

既定では Node.js があると Copilot を読み込みます。使わない場合は、初回起動前に `(setq my/copilot-enabled nil)` を `custom/custom.el` に書くと、関連パッケージの取得も省けます。

1. Node.js がなければ `~/.emacs.d` で `./emacs-setup.sh --setup-node` を実行します。
2. Emacs を再起動し、`M-x copilot-install-server` を実行します。npm による導入が終わったら、`M-x copilot-login` で認証します。
3. プログラムのファイルを開くと補完が始まります。今のバッファで切り替えるには `C-c j m`、[チャット](docs/keybindings.md#github-copilot)を開くには `C-c J J` を押します。

全体の設定は `M-x my/copilot-toggle` で自動判定と無効を切り替え、再起動で反映します。

## 保守

[設定ファイルと保存先](docs/architecture.md) · [パッケージの更新と復元](docs/packages.md) · [テストの実行](docs/testing.md)

### クリーンアップ

キャッシュを消すときは **Emacs をすべて終了**し、`~/.emacs.d` で `./emacs-setup.sh --clean-cache` を実行します。
削除するのは `var/cache/` と `var/tmp/` だけです。

- `--clean` は `var/` 全体を削除します。**バックアップ・自動保存・履歴・保存したチャットも失われます。** 文法や補完サーバー、スクリプトが入れた旧版の clangd も削除対象です。
- `--clean-all` はさらに `loads/straight/` とスクリプトが入れた全版の clangd を削除します。未コミットの変更を退避し、実行後は **起動前に** `git restore -- loads/straight/versions/default.el` でパッケージの版指定を戻してください。

このスクリプトで導入した Emacs を更新するには、`./emacs-setup.sh --uninstall` で本体とソースを取り除いてから、新しい版を `--install` します。その他の操作は `./emacs-setup.sh --help` で確認できます。
