<!-- -*- gfm -*- -->
# パッケージ管理

通常は Emacs を起動するだけで、[straight.el](https://github.com/radian-software/straight.el) が不足分を取得します。
各パッケージの版は [lockfile](../loads/straight/versions/default.el) に Git のコミットとして記録しています。

[オフラインで使う](#アーカイブと復元) · [ビルドし直す](#手動リビルド) · [版を更新する](#更新と-lockfile)

## アーカイブと復元

ネットワークに接続できないマシンへ、別のマシンで取得したパッケージを移せます。
両方のマシンで同じ版の設定を `~/.emacs.d` に用意し、そのディレクトリで作業します。

### 接続できるマシンで準備する

1. `emacs -nw` で一度起動して終了します。移行先と端末の子フレーム対応、Node.js の有無、[Copilot 設定](../README.md#copilot-の有効と無効)をそろえます。
   移行先で `DISPLAY` を使う場合は、作成元でも起動前に `DISPLAY` を設定して `xclip` パッケージを取得します。
2. `./emacs-setup.sh --packing-package` を実行します。
3. 生成された `package.tar.gz` を移行先の `~/.emacs.d/` にコピーします。

アーカイブには `loads/straight/repos/` **全体**と lockfile が入ります。ビルド結果や clangd、tree-sitter 文法、Node.js、Copilot サーバーは含みません。

### 移行先で復元する

1. `emacs --version` で 31.1 以上を確認します。必要な[外部ツール](../README.md#外部ツール)は別途用意します。
2. 移行先に Node.js があり、アーカイブに Copilot がなければ、`custom/custom.el` に `(setq my/copilot-enabled nil)` と書きます。不足分のダウンロードを防ぐためです。
3. Emacs をすべて終了します。**既存の `loads/straight/` は lockfile ごと置き換わる**ので、残したい変更を別の場所に保存します。
4. `./emacs-setup.sh --extract-package` を実行し、成功したら `emacs -nw` で起動します。

復元時に `var/cache/eln-cache/` を消して全パッケージをビルドし直します。成功すると退避した旧版は削除されます。履歴やバックアップは残ります。

### 復元に失敗したら

**`--clean` は実行しないでください。** まずエラーに表示されたファイルを確認します。
`loads/` がシンボリックリンクの場合や、アーカイブに `straight.el/bootstrap.el` や lockfile がない場合は置き換え前に止まります。

置き換え後のビルドに失敗した場合は、Emacs を終了したまま `loads/straight.bak` の有無を確認します。

- **ある場合**は元のパッケージがそこに残っています。新しい `loads/straight/` を未使用の別名に移し、`loads/straight.bak` を `loads/straight` に戻します。`.bak` が残ったままでは再実行できません。
- **ない場合**は退避した旧版がありません。今あるファイルは消さず、個人設定の読み込みエラーやアーカイブの不足を解消してから再試行します。

## 手動リビルド

Emacs でパッケージのソースを保存した場合や `M-x straight-pull-all` で更新した場合は、次回起動時に変更分だけビルドされます。
シェルから `loads/straight/repos/` の中を Git で変更したときは `M-x straight-check-all` で変更を検出します。
全パッケージを作り直すには `M-x straight-rebuild-all` を実行し、Emacs を再起動します。

## 更新と lockfile

1. Node.js と Copilot が有効な環境で `M-x straight-pull-all` を実行し、Emacs を終了します。
2. `~/.emacs.d` で `make test STRAIGHT_DIR="$HOME/.emacs.d/loads/straight"` を実行し、更新した版を[テスト](testing.md#ターゲット一覧)します。
3. Emacs を起動し、`M-x straight-freeze-versions` で現在の版を記録します。
4. `git diff -- loads/straight/versions/default.el` を確認します。環境の違いだけで消えた `xclip`、`emacs-corfu-terminal`、`popon` などの行を戻してから、設定変更と一緒にコミットします。

パッケージの追加・削除でも手順 3、4 を行います。環境によって導入しないものは [CI 設定](../.github/workflows/test.yml) の `LOCK_ALLOW_MISSING` に指定します。
削除や組み込み版への切り替えでは、古いキャッシュが残らないよう `straight-v<N>-` の番号も上げます。

版の確認だけなら `make check-lockfile` を使います。普段の環境で `M-x straight-thaw-versions` を実行すると、記録していない更新が巻き戻ります。

### 組み込みパッケージの固定

`use-package`、`bind-key`、`compat`、`seq`、`transient`、`project`、`org`、`jsonrpc`、`track-changes` は Emacs 同梱版を使うため、lockfile に載りません。
`editorconfig` は外部版を使います。Emacs 31.1 同梱版では、Copilot が C/C++ の tree-sitter モードで字下げ幅を正しく取得できないためです。
