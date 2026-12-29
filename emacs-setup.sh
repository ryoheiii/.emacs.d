#!/bin/bash

# 失敗・未定義変数・パイプ途中の失敗で停止する。
# -E は ERR トラップを子の実行環境にも引き継ぐ（現在は ERR トラップなし）。
set -Eeuo pipefail

##### 設定 #####
readonly EMACS_DIR="$HOME/.emacs.d"
readonly LOADS_DIR="$EMACS_DIR/loads"
readonly PACKAGE_DIR="straight"
# setup-treesit（文法の取得元・固定タグ・導入先は下記の Elisp で定義）
readonly TREESIT_LIB="$LOADS_DIR/site-elisp/my-treesit.el"
# Emacs のソース保存先とインストール先
readonly DL_DIR="$HOME/.local/downloads"
readonly EMACS_SRC_DIR="$DL_DIR/emacs"
readonly EMACS_INSTALL_PREFIX="$HOME/.local"
# Node.js のオフライン導入先
readonly NODE_DL_DIR="$DL_DIR/node"
readonly NODE_INSTALL_BASE="$HOME/.local/share/nodejs"
readonly NODE_ACTIVE_LINK="$HOME/.local/node"
readonly NODE_INSTALL_NAME_PATTERN='^node-v[0-9]+\.[0-9]+\.[0-9]+-linux-(x64|arm64|armv7l)$'
# fnm をこのスクリプトが導入したことを示す印。--uninstall-node の削除判定に使う。
readonly FNM_OWNED_MARKER=".installed-by-emacs-setup"
# setup-clangd（公式安定版バイナリと、端末・Emacs 共通の実行入口）
readonly CLANGD_INSTALL_BASE="$HOME/.local/share/clangd"
readonly CLANGD_BIN_DIR="$HOME/.local/bin"
readonly CLANGD_OWNED_MARKER=".installed-by-emacs-setup"
# 実行時データとキャッシュの削除対象
readonly VAR_DIR="$EMACS_DIR/var"
# early-init.el を読まない emacs --batch が作る迷子の eln-cache。
# 本設定での正規の保存先は var/cache/eln-cache/ で、こちらは読み込み経路からも外れている。
readonly STRAY_ELN_DIR="$EMACS_DIR/eln-cache"
# パッケージのアーカイブと復元対象
readonly PACKAGE_ARCHIVE="$EMACS_DIR/package.tar.gz"
readonly PACKAGE_REPOS="$PACKAGE_DIR/repos"
readonly PACKAGE_LOCKFILE="$PACKAGE_DIR/versions/default.el"
# 取得元。環境変数で上書きできる。
# 接頭辞は Emacs 本体の EMACS_UNIBYTE 等と衝突しないよう EMACS_SETUP_ で揃える。
EMACS_SETUP_MIRROR_URL="${EMACS_SETUP_MIRROR_URL:-https://ftp.jaist.ac.jp/pub/GNU/emacs}"
EMACS_SETUP_UPSTREAM_URL="${EMACS_SETUP_UPSTREAM_URL:-https://ftp.gnu.org/gnu/emacs}"
# 一覧の取得先はダウンロード元と別変数にする。curl は file:// でディレクトリの
# 中身を返さないため、テストからファイルを直接指定できる必要がある。
EMACS_SETUP_INDEX_URL="${EMACS_SETUP_INDEX_URL:-$EMACS_SETUP_MIRROR_URL/}"


##### バリデーション #####
is_emacs_version() {
    [[ "$1" =~ ^[0-9]+\.[0-9]+(\.[0-9]+)?$ ]]
}

validate_version() {
    local ver="$1"
    if ! is_emacs_version "$ver"; then
        echo "Error: Invalid version format '$ver'. Expected format: NN.N or NN.N.N (e.g., 30.1, 29.4.1)" >&2
        exit 1
    fi
}

##### ヘルプ #####
# --help（正常系）は stdout、エラー経路からの呼び出しは stderr へ出す。
# エラーメッセージだけを stderr にしても、ヘルプ本文が stdout に出ていては
# 「エラー時に stdout が空」にならない。
usage() {
    local code="${1:-1}"
    local fd=1
    [ "$code" -eq 0 ] || fd=2
    cat >&"$fd" << EOF
Usage: $0 <action> [options]
       One action per run. Only --setup and --install take options.

Options:
  -s, --setup [-g|--gui <gtk3|lucid|pgtk|no>]
                            Install required dependencies for Emacs.
                            Install the latest stable clangd (>= 20)
                            from the official clangd release archive.
                            Only "no" changes the result: it skips the GUI
                            packages. gtk3 / lucid / pgtk are equivalent to
                            the default (install everything).
  -n, --setup-node          Install Node.js (offline tarball or fnm fallback).
                            Required only for GitHub Copilot.
  -t, --setup-treesit       Build the C/C++ tree-sitter grammars into
                            var/packages/tree-sitter/. Included in --setup when a
                            tree-sitter enabled Emacs is already available; run
                            it after --install otherwise.
  --uninstall-node          Uninstall Node.js (offline install and/or fnm).
  --uninstall-clangd        Remove clangd versions installed by this script
                            and their ~/.local/bin/clangd link (Linux only).
  -l, --list                List available Emacs versions for installation.
  -i <ver>, --install <ver> [-g|--gui <gtk3|lucid|pgtk|no>]
                            Install Emacs <ver> with optional GUI backend.
  -u, --uninstall           Uninstall the locally installed Emacs and remove its
                            source tree ($EMACS_SRC_DIR).
  --clean-cache             Remove only var/cache/ and var/tmp/.
                            History, backups and installed tools are kept.
  -c, --clean               Remove var/ (straight packages kept).
                            This includes unrecoverable user data such as
                            minibuffer history, cursor positions and undo
                            history and saved chats — not just caches.
                            Also removes a stray .emacs.d/eln-cache/ left by an
                            emacs --batch run that skipped early-init.el.
                            A symlink at that path is kept, not removed.
                            Also removes owned, inactive clangd versions.
                            Clangd cleanup is skipped outside Linux.
  -C, --clean-all           Same as --clean, and also removes the packages.
                            Also uninstalls all clangd versions owned by this
                            script and their executable link.
  -p, --packing-package     Archive $PACKAGE_DIR/repos and $PACKAGE_DIR/versions/default.el
                            into $PACKAGE_ARCHIVE
                            (build/ is regenerated by --extract-package).
  -x, --extract-package     Extract the package archive to .emacs.d/loads/$PACKAGE_DIR,
                            discard var/cache/eln-cache/ and rebuild every
                            package with straight-rebuild-all. If the build fails,
                            the previous tree is kept as loads/$PACKAGE_DIR.bak.
  -h, --help                Show this help message.

Environment:
  EMACS_SETUP_MIRROR_URL    Download mirror  (default: ftp.jaist.ac.jp)
  EMACS_SETUP_UPSTREAM_URL  Fallback source  (default: ftp.gnu.org)
  EMACS_SETUP_INDEX_URL     Index for --list (default: \$EMACS_SETUP_MIRROR_URL/)

Examples:
  $0 --setup
  $0 --setup --gui no            # Skip GUI dependencies (terminal only).
  $0 --setup-node                # Install Node.js for GitHub Copilot.
  $0 --setup-treesit             # Install the C/C++ tree-sitter grammars.
  $0 --uninstall-node
  $0 --uninstall-clangd
  $0 --list
  $0 --install 31.1              # Install Emacs version 31.1.
  $0 --uninstall
  $0 --clean-cache
  $0 --clean
  $0 --clean-all
  $0 --packing-package
  $0 --extract-package
EOF
    exit "$code"
}

##### 実行前チェック #####
# 必要なコマンドはアクションごとに異なる。一律に確認すると、
# --help など、追加コマンドを使わないアクションまで環境依存で失敗する。
require_commands() {
    local missing=() cmd
    for cmd in "$@"; do
        command -v "$cmd" >/dev/null 2>&1 || missing+=("$cmd")
    done
    if [ "${#missing[@]}" -gt 0 ]; then
        echo "Error: 次のコマンドが必要です: ${missing[*]}" >&2
        exit 1
    fi
}

# apt-get 前提の処理は Linux 専用である。スクリプト全体は拒否しない
# （--clean や --packing-package は他の環境でも動く）。
require_linux() {
    if [ "$(uname)" != Linux ]; then
        echo "Error: この操作は Linux (Debian/Ubuntu) 専用です。" >&2
        echo "       macOS では homebrew-emacs-plus などを利用してください。" >&2
        exit 1
    fi
}

##### GUI オプションの検証 #####
# --install と --setup で同じ語彙・同じ既定値を使う。
validate_gui_toolkit() {
    case "$1" in
        gtk3|lucid|pgtk|no) return 0 ;;
        *)
            echo "Unsupported GUI type: $1" >&2
            echo "Supported GUI types: gtk3 (default), lucid, pgtk, no" >&2
            exit 1
            ;;
    esac
}

##### Node.js オフラインアーカイブの検索 #####
# 候補なしは空出力で成功とし、検索自体の失敗だけを非ゼロで返す。
find_node_tarball() {
    local machine arch
    if [ ! -e "$NODE_DL_DIR" ] && [ ! -L "$NODE_DL_DIR" ]; then
        return 0
    fi
    [ -d "$NODE_DL_DIR" ] || return 1
    machine="$(uname -m)" || return 1
    case "$machine" in
        x86_64)  arch=x64 ;;
        aarch64) arch=arm64 ;;
        armv7l)  arch=armv7l ;;
        *)
            echo "Warning: Unsupported architecture for offline install: $machine" >&2
            return 0
            ;;
    esac
    # pipefail で途中の失敗も呼び出し元へ返す。
    find -H "$NODE_DL_DIR" -maxdepth 1 -name "node-v*-linux-${arch}.tar.xz" \
        | sort -V | tail -n 1
}

##### Node.js オフラインインストール #####
# 展開・実行検証が完了するまで既存の版とリンクには触れない。
setup_node_offline() (
    require_commands python3 tar mktemp
    local tarball="$1" topdir members member staging live backup link_stage
    local had_live=no installed=no committed=no had_active=no link_started=no
    local node_version npm_version
    # 同版の再導入では旧版を削除するため、リンク先を管理対象にしない。
    if [ -L "$NODE_INSTALL_BASE" ]; then
        echo "Error: $NODE_INSTALL_BASE が symlink のため導入先に使いません。" >&2
        exit 1
    fi
    mkdir -p "$NODE_INSTALL_BASE"
    members="$(tar -tf "$tarball")"
    topdir="${members%%/*}"
    if [[ ! "$topdir" =~ $NODE_INSTALL_NAME_PATTERN ]]; then
        echo "Error: Node.js アーカイブの最上位ディレクトリが不正です。" >&2
        exit 1
    fi
    while IFS= read -r member; do
        case "/$member/" in
            *'/../'*|*'/./'*) echo "Error: アーカイブに不正な相対パスがあります。" >&2; exit 1 ;;
        esac
        case "$member" in
            "$topdir"|"$topdir/"*) ;;
            *) echo "Error: アーカイブに別の最上位パスがあります。" >&2; exit 1 ;;
        esac
    done <<< "$members"
    if [ "$(basename "$tarball")" != "$topdir.tar.xz" ]; then
        echo "Error: tarball 名と内容の版が一致しません。" >&2
        exit 1
    fi
    # 通常ファイル・ディレクトリ・内部リンクだけを許可する。
    python3 - "$tarball" "$topdir" <<'NODE_VALIDATE'
import posixpath
import sys
import tarfile
from pathlib import PurePosixPath
archive, root = sys.argv[1:]
with tarfile.open(archive) as source:
    members = source.getmembers()
    paths = [PurePosixPath(member.name) for member in members]
    if len(set(paths)) != len(paths):
        sys.exit('Error: duplicate archive member')
    symlinks = {path for member, path in zip(members, paths) if member.issym()}
    for member, path in zip(members, paths):
        # symlink の親を通る展開は、字面の相対パスと実際の宛先が一致しない。
        if any(parent in symlinks for parent in path.parents):
            sys.exit('Error: archive member traverses a symbolic link')
        if path.is_absolute() or '..' in path.parts or path.parts[0] != root:
            sys.exit('Error: archive path is outside the expected directory')
        if not (member.isfile() or member.isdir() or member.issym() or member.islnk()):
            sys.exit('Error: unsupported archive member type')
        if member.issym() or member.islnk():
            base = str(path.parent) if member.issym() else ''
            target = PurePosixPath(posixpath.normpath(posixpath.join(base, member.linkname)))
            if target.is_absolute() or not target.parts or target.parts[0] != root:
                sys.exit('Error: archive link leaves the expected directory')
            if member.islnk() and any(parent in symlinks for parent in target.parents):
                sys.exit('Error: hard link traverses a symbolic link')
NODE_VALIDATE
    live="$NODE_INSTALL_BASE/$topdir"
    backup="$live.bak"
    if [ -e "$backup" ] || [ -L "$backup" ]; then
        echo "Error: 前回の退避先 $backup を確認してください。" >&2
        exit 1
    fi
    if [ -e "$NODE_ACTIVE_LINK" ] && [ ! -L "$NODE_ACTIVE_LINK" ]; then
        echo "Error: $NODE_ACTIVE_LINK が symlink ではありません。" >&2
        exit 1
    fi
    staging="$(mktemp -d "$NODE_INSTALL_BASE/.install-XXXXXX")"
    link_stage=""
    # commit 前の失敗・シグナルでは旧版へ戻す。復元失敗時の .bak は保持する。
    trap '
        rc=$?
        trap "" INT TERM
        if [ "$committed" = no ]; then
            if [ "$installed" = yes ]; then rm -rf "$live" || rc=1; fi
            if [ "$had_live" = yes ] && { [ -e "$backup" ] || [ -L "$backup" ]; }; then
                if ! mv_replace "$backup" "$live"; then
                    echo "Error: 復元に失敗しました。$backup を保持しています。" >&2
                    rc=1
                fi
            fi
            if [ "$link_started" = yes ]; then
                if [ "$had_active" = yes ]; then
                    if ! mv_replace_file "$link_stage/old-node" "$NODE_ACTIVE_LINK"; then
                        echo "Error: 旧リンクを $link_stage/old-node に保持しています。" >&2
                        link_stage=""
                        rc=1
                    fi
                else
                    rm -f "$NODE_ACTIVE_LINK" || rc=1
                fi
            fi
        fi
        rm -rf "$staging" || rc=1
        if [ -n "$link_stage" ]; then rm -rf "$link_stage" || rc=1; fi
        exit "$rc"
    ' EXIT
    trap 'exit 130' INT
    trap 'exit 143' TERM
    tar -xJf "$tarball" -C "$staging"
    python3 - "$staging/$topdir" <<'NODE_LINKS'
import sys
from pathlib import Path
root = Path(sys.argv[1]).resolve()
for path in root.rglob('*'):
    if path.is_symlink() and not path.resolve().is_relative_to(root):
        sys.exit('Error: extracted link leaves staging')
NODE_LINKS
    local node_bin="$staging/$topdir/bin/node" npm_bin="$staging/$topdir/bin/npm"
    if [ ! -x "$node_bin" ] || [ ! -x "$npm_bin" ]; then
        echo "Error: node または npm が実行できません。" >&2
        exit 1
    fi
    node_version="$("$node_bin" --version)"
    npm_version="$(PATH="$staging/$topdir/bin:$PATH" "$npm_bin" --version)"
    if [[ ! "$node_version" =~ ^v[0-9]+\.[0-9]+\.[0-9]+$ ]] ||
       [[ ! "$npm_version" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
        echo "Error: node または npm のバージョン出力が不正です。" >&2
        exit 1
    fi
    if [[ "$topdir" != "node-$node_version-linux-"* ]]; then
        echo "Error: node の版と tarball 名が一致しません。" >&2
        exit 1
    fi
    link_stage="$(mktemp -d "$HOME/.local/.node-link-XXXXXX")"
    # 相対リンク・切れたリンクも、元のリンク文字列のまま退避する。
    if [ -L "$NODE_ACTIVE_LINK" ]; then
        cp -P "$NODE_ACTIVE_LINK" "$link_stage/old-node"
        had_active=yes
    fi
    ln -s "$live" "$link_stage/node"
    # rename 後の異常終了にも備え、各移動の前に復元対象を記録する。
    if [ -e "$live" ] || [ -L "$live" ]; then
        had_live=yes
        mv_replace "$live" "$backup"
    fi
    installed=yes
    mv_replace "$staging/$topdir" "$live"
    link_started=yes
    mv_replace_file "$link_stage/node" "$NODE_ACTIVE_LINK"
    committed=yes
    if [ "$had_live" = yes ]; then rm -rf "$backup"; fi
    printf 'node: %s\nnpm: %s\npath: %s/bin/node\n' "$node_version" "$npm_version" "$NODE_ACTIVE_LINK"
    echo "Node.js installation complete."
    echo "以下を ~/.bashrc や ~/.zshrc に追加してください:"
    # シェル設定へ貼り付ける文字列をそのまま表示する。
    # shellcheck disable=SC2016
    echo '  export PATH="$HOME/.local/node/bin:$PATH"'
)

##### Node.js インストール（fnm 経由） #####
setup_node_fnm() {
    echo "Setting up Node.js via fnm..."

    local FNM_DIR="$HOME/.local/share/fnm"

    # fnm インストール
    if ! command -v fnm &>/dev/null && [ ! -x "$FNM_DIR/fnm" ]; then
        # fnm 本体が無くても以前の node-versions や設定が残っていることがある。
        local new_dir=no installer
        if [ ! -e "$FNM_DIR" ] && [ ! -L "$FNM_DIR" ]; then
            new_dir=yes
        fi
        echo "Installing fnm to $FNM_DIR ..."
        # 転送途中のスクリプトを実行しないよう、取得の成功を先に確認する。
        if ! installer=$(curl -fsSL --connect-timeout 10 --max-time 60 https://fnm.vercel.app/install); then
            echo "Error: fnm インストーラーの取得に失敗しました。" >&2
            exit 1
        fi
        bash -s -- --install-dir "$FNM_DIR" --skip-shell <<< "$installer"
        # インストール成功を検証（実行可能かチェック）
        if [ ! -x "$FNM_DIR/fnm" ]; then
            echo "Error: fnm installation failed." >&2
            exit 1
        fi
        # --uninstall-node で丸ごと削除してよい新規導入先だけに印を付ける。
        if [ "$new_dir" = yes ] && [ ! -L "$FNM_DIR" ]; then
            : > "$FNM_DIR/$FNM_OWNED_MARKER"
        fi
    fi

    export PATH="$FNM_DIR:$PATH"

    # fnm が実行可能か最終検証
    if ! command -v fnm &>/dev/null; then
        echo "Error: fnm is not executable after installation." >&2
        exit 1
    fi

    local fnm_env node_version npm_version
    fnm_env="$(fnm env --shell bash)"
    [ -n "$fnm_env" ] || { echo "Error: fnm env が空です。" >&2; exit 1; }
    eval "$fnm_env"

    # Node.js 22 LTS をインストール・デフォルト化
    fnm install 22
    fnm default 22
    fnm use 22

    echo ""
    node_version="$(node --version)"
    npm_version="$(npm --version)"
    if [[ ! "$node_version" =~ ^v22\.[0-9]+\.[0-9]+$ ]] ||
       [[ ! "$npm_version" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
        echo "Error: fnm の Node.js 22 / npm を検証できません。" >&2
        exit 1
    fi
    echo "Node.js $node_version (npm $npm_version) installed via fnm."
    echo ""
    echo "=== シェル設定 ==="
    echo "以下を ~/.bashrc や ~/.zshrc に追加してください:"
    # 実際の fnm バイナリのディレクトリを案内（既存 fnm 流用時のパスずれを防止）
    local fnm_bin_dir
    fnm_bin_dir="$(dirname "$(command -v fnm)")"
    echo "  export PATH=\"${fnm_bin_dir/#"$HOME"/\$HOME}:\$PATH\""
    # シェル設定へ貼り付ける文字列そのものを出すため、ここは展開させない
    # shellcheck disable=SC2016
    echo '  eval "$(fnm env)"'
}

##### Node.js セットアップ（オフライン優先、fnm フォールバック） #####
setup_node() {
    local tarball
    if ! tarball="$(find_node_tarball)"; then
        echo "Error: Node.js のオフラインアーカイブを検索できません。" >&2
        exit 1
    fi
    if [ -n "$tarball" ]; then
        setup_node_offline "$tarball"
        return
    fi
    echo "No offline tarball found in $NODE_DL_DIR. Falling back to fnm..."
    setup_node_fnm
}

##### Node.js アンインストール #####
uninstall_node() {
    echo "Uninstalling Node.js..."
    local found=false

    # オフラインインストールの削除
    if [ -L "$NODE_ACTIVE_LINK" ]; then
        # リンク先が消えている dangling link はリンクだけを消す（target は空のまま）。
        # readlink -f は親ディレクトリが無いと無出力で失敗するため、先に生の readlink で
        # リンク値を読み、リンク先が実在するときだけ正規化する。readlink 自体の失敗は
        # dangling link と区別して握り潰さない。
        local target="" link_value real_install_base=""
        if ! link_value="$(readlink "$NODE_ACTIVE_LINK")"; then
            echo "Error: $NODE_ACTIVE_LINK のリンク値を読めません。" >&2
            exit 1
        fi
        if [ -e "$NODE_ACTIVE_LINK" ]; then
            if ! target="$(readlink -f "$NODE_ACTIVE_LINK")"; then
                echo "Error: $NODE_ACTIVE_LINK のリンク先を解決できません。" >&2
                exit 1
            fi
            if [ -d "$NODE_INSTALL_BASE" ] && [ ! -L "$NODE_INSTALL_BASE" ]; then
                if ! real_install_base="$(readlink -f "$NODE_INSTALL_BASE")"; then
                    echo "Error: $NODE_INSTALL_BASE を解決できません。" >&2
                    exit 1
                fi
            fi
        fi
        # 管理外の版や削除できなかった版は、利用中の入口リンクも残す。
        if [ -z "$target" ]; then
            rm -f "$NODE_ACTIVE_LINK"
            echo "Removed symlink: $NODE_ACTIVE_LINK (dangling -> $link_value)"
            found=true
        elif [ -d "$target" ] && [ -n "$real_install_base" ] &&
             [ "${target%/*}" = "$real_install_base" ] &&
             [[ ${target##*/} =~ $NODE_INSTALL_NAME_PATTERN ]]; then
            rm -rf "$target"
            echo "Removed directory: $target"
            rm -f "$NODE_ACTIVE_LINK"
            echo "Removed symlink: $NODE_ACTIVE_LINK"
            found=true
        else
            echo "Warning: Skipped deletion of $NODE_ACTIVE_LINK (unknown Node.js installation)" >&2
        fi

        # インストールベースディレクトリが空なら削除
        if [ "$found" = true ] && [ -d "$NODE_INSTALL_BASE" ] && [ ! -L "$NODE_INSTALL_BASE" ]; then
            local remaining
            if ! remaining="$(ls -A "$NODE_INSTALL_BASE")"; then
                echo "Error: $NODE_INSTALL_BASE の内容を確認できません。" >&2
                exit 1
            fi
            if [ -z "$remaining" ]; then
                rmdir "$NODE_INSTALL_BASE"
            fi
        fi
    fi

    # fnm インストールの削除
    # 既存 fnm を流用した場合は利用者の資産（全 Node バージョンと設定）であるため
    # 削除しない。このスクリプトが導入した印がある場合だけディレクトリごと消す。
    local FNM_DIR="$HOME/.local/share/fnm"
    if [ -d "$FNM_DIR" ]; then
        if [ ! -L "$FNM_DIR" ] && [ -f "$FNM_DIR/$FNM_OWNED_MARKER" ] &&
           [ ! -L "$FNM_DIR/$FNM_OWNED_MARKER" ]; then
            rm -rf "${FNM_DIR:?}"
            echo "Removed fnm directory: $FNM_DIR"
            found=true
        else
            echo "Skipped $FNM_DIR (not installed by this script)."
            echo "  このスクリプト導入分の Node だけ消すには: fnm uninstall 22"
        fi
    fi

    if [ "$found" = false ]; then
        echo "No Node.js installation found."
    else
        echo "Node.js uninstallation complete."
    fi
}

##### clangd の最新安定版 #####
# OS 標準パッケージは古く、apt.llvm.org は安定系列も nightly ビルドである。
# clangd 公式の最新安定版 ZIP を使い、同梱の lib/ も含めて配置する。
# https://clangd.llvm.org/installation#standalone-zip-releases を参照。
# 親ディレクトリの inode を使い、削除後も残るロックファイルを作らずに排他する。
# 呼び出し元のサブシェル終了まで FD を保持し、導入先の削除・再作成とも競合しない。
lock_clangd() {
    require_commands flock
    if ! mkdir -p "$HOME/.local/share"; then
        echo "Error: clangd の排他用ディレクトリを作成できません。" >&2
        return 1
    fi
    if ! exec {clangd_lock_fd}<"$HOME/.local/share"; then
        echo "Error: clangd の排他用ディレクトリを開けません。" >&2
        return 1
    fi
    if ! flock -x "$clangd_lock_fd"; then
        echo "Error: clangd の排他を取得できません。" >&2
        return 1
    fi
}

setup_clangd() (
    local release_json stable major asset digest work_dir installed active target clangd_lock_fd
    local had_link=no link_changed=no target_created=no committed=no keep_work_dir=no
    if [ "$(uname -m)" != x86_64 ]; then
        echo "Error: clangd 公式の Linux 安定版 ZIP は x86_64 向けです。" >&2
        exit 1
    fi
    sudo apt-get install -y ca-certificates curl jq unzip util-linux
    require_commands curl jq unzip sha256sum
    lock_clangd
    if ! release_json=$(curl -fsSL --connect-timeout 10 --max-time 60 \
        https://api.github.com/repos/clangd/clangd/releases/latest); then
        echo "Error: clangd の最新安定版を取得できません。" >&2
        exit 1
    fi
    if ! stable=$(printf '%s\n' "$release_json" | jq -er \
        'select(.draft == false and .prerelease == false) | .tag_name
         | select(test("^[0-9]+\\.[0-9]+\\.[0-9]+$"))'); then
        echo "Error: clangd の安定版情報が不正です。" >&2
        exit 1
    fi
    major=${stable%%.*}
    # C-t e の callHierarchy/outgoingCalls は clangd 20 以降で利用できる。
    if [ "$major" -lt 20 ]; then
        echo "Error: clangd の安定版 $stable は推奨要件 (20 以降) を満たしません。" >&2
        exit 1
    fi
    asset="https://github.com/clangd/clangd/releases/download/$stable/clangd-linux-$stable.zip"
    if ! digest=$(printf '%s\n' "$release_json" | jq -er --arg url "$asset" \
        '.assets[] | select(.browser_download_url == $url) | .digest
         | select(test("^sha256:[0-9a-f]{64}$")) | ltrimstr("sha256:")'); then
        echo "Error: clangd $stable の公式 Linux 配布物を確認できません。" >&2
        exit 1
    fi
    if [ -L "$CLANGD_INSTALL_BASE" ]; then
        echo "Error: $CLANGD_INSTALL_BASE が symlink のため導入先に使いません。" >&2
        exit 1
    fi
    mkdir -p "$CLANGD_INSTALL_BASE" "$CLANGD_BIN_DIR"
    if [ -e "$CLANGD_BIN_DIR/clangd" ] && [ ! -L "$CLANGD_BIN_DIR/clangd" ]; then
        echo "Error: $CLANGD_BIN_DIR/clangd が通常ファイルのため上書きしません。" >&2
        exit 1
    fi
    # 同一ファイルシステム上で、検証済みのディレクトリとリンクだけを切り替える。
    if ! work_dir=$(mktemp -d "$CLANGD_INSTALL_BASE/.install-XXXXXX"); then
        echo "Error: clangd 導入用の一時ディレクトリを作成できません。" >&2
        exit 1
    fi
    target="$CLANGD_INSTALL_BASE/clangd_$stable"
    # 本体・入口の確定前に失敗した場合は、元のリンク値と配置を復元する。
    # EXIT trap から間接的に呼ぶため、直接呼び出しを探す警告だけを抑止する。
    # shellcheck disable=SC2329
    rollback_clangd_setup() {
        local rc=$?
        trap - EXIT
        if [ "$committed" = no ]; then
            if [ "$link_changed" = yes ]; then
                if [ "$had_link" = yes ]; then
                    if ! mv -Tf "$work_dir/previous-link" "$CLANGD_BIN_DIR/clangd"; then
                        echo "Error: 旧 clangd リンクを復元できません。退避先: $work_dir/previous-link" >&2
                        keep_work_dir=yes
                        rc=1
                    fi
                elif ! rm -f "$CLANGD_BIN_DIR/clangd"; then
                    echo "Error: 未確定の clangd リンクを削除できません。" >&2
                    keep_work_dir=yes
                    rc=1
                fi
            fi
            if [ "$target_created" = yes ] && [ "$keep_work_dir" = no ]; then
                if ! rm -rf "$target"; then rc=1; fi
            fi
        fi
        if [ "$keep_work_dir" = no ]; then
            if ! rm -rf "$work_dir"; then rc=1; fi
        fi
        exit "$rc"
    }
    trap 'rollback_clangd_setup' EXIT
    if [ -L "$target" ]; then
        echo "Error: $target が symlink のため既存の配置を保持します。" >&2
        exit 1
    fi
    if [ -L "$CLANGD_BIN_DIR/clangd" ]; then
        local previous_link
        previous_link=$(readlink "$CLANGD_BIN_DIR/clangd")
        ln -s "$previous_link" "$work_dir/previous-link"
        had_link=yes
    fi
    if [ ! -e "$target" ]; then
        echo "Downloading official stable clangd $stable..."
        if ! curl -fsSL --connect-timeout 10 --max-time 300 "$asset" -o "$work_dir/clangd.zip"; then
            echo "Error: clangd $stable の取得に失敗しました。" >&2
            exit 1
        fi
        if ! printf '%s  %s\n' "$digest" "$work_dir/clangd.zip" | sha256sum -c -; then
            echo "Error: clangd の配布物の SHA-256 が一致しません。" >&2
            exit 1
        fi
        if ! unzip -q "$work_dir/clangd.zip" -d "$work_dir"; then
            echo "Error: clangd の展開に失敗しました。" >&2
            exit 1
        fi
        if ! installed=$("$work_dir/clangd_$stable/bin/clangd" --version); then
            echo "Error: 取得した clangd を実行できません。" >&2
            exit 1
        fi
    else
        # 再実行時は既存の同版を検査して再利用し、古い版は残す。
        if ! installed=$("$target/bin/clangd" --version); then
            echo "Error: $target の clangd を実行できません。" >&2
            exit 1
        fi
    fi
    installed=$(printf '%s\n' "$installed" \
        | sed -nE 's/^.*clangd version ([0-9]+\.[0-9]+\.[0-9]+)( .*)?$/\1/p')
    if [ "$installed" != "$stable" ]; then
        echo "Error: clangd が最新安定版 $stable と一致しません (検出: $installed)。" >&2
        exit 1
    fi
    if [ ! -e "$target" ]; then
        # 取得・検証を終えた新規配置だけに所有印を付け、既存の手動配置は所有扱いしない。
        : > "$work_dir/clangd_$stable/$CLANGD_OWNED_MARKER"
        target_created=yes
        mv -T "$work_dir/clangd_$stable" "$target"
    fi
    ln -s "$target/bin/clangd" "$work_dir/clangd-link"
    link_changed=yes
    mv -Tf "$work_dir/clangd-link" "$CLANGD_BIN_DIR/clangd"
    hash -r
    if ! active=$(clangd --version); then
        echo "Error: PATH 上の clangd を実行できません。" >&2
        echo "       export PATH=\"\$HOME/.local/bin:\$PATH\" をシェル設定に追加してください。" >&2
        exit 1
    fi
    active=$(printf '%s\n' "$active" \
        | sed -nE 's/^.*clangd version ([0-9]+\.[0-9]+\.[0-9]+)( .*)?$/\1/p')
    if [ "$active" != "$stable" ]; then
        echo "Error: PATH 上の clangd が最新安定版 $stable と一致しません (検出: $active)。" >&2
        echo "       export PATH=\"\$HOME/.local/bin:\$PATH\" をシェル設定に追加してください。" >&2
        exit 1
    fi
    committed=yes
    echo "clangd $stable を $CLANGD_BIN_DIR/clangd に導入しました。"
)

##### clangd の旧版整理・アンインストール #####
# old は使用中の版を保持し、all はこのスクリプトが導入した全版を削除する。
# インストール先や各版の symlink を辿らず、所有印のある通常ディレクトリだけを扱う。
cleanup_clangd() (
    local mode="$1" base active="" dir name clangd_lock_fd entry_target="" link_removed=no
    # GNU coreutils と flock を使う clangd 管理は Linux 専用。
    # 非 Linux でも従来の Emacs clean は継続できるよう、ここだけスキップする。
    if [ "$(uname)" != Linux ]; then
        echo "Skipping clangd cleanup (Linux only)." >&2
        return 0
    fi
    [ -e "$CLANGD_INSTALL_BASE" ] || [ -L "$CLANGD_INSTALL_BASE" ] || return 0
    lock_clangd
    if [ -L "$CLANGD_INSTALL_BASE" ]; then
        echo "Skipping $CLANGD_INSTALL_BASE (symlink)." >&2
        return 0
    fi
    [ -d "$CLANGD_INSTALL_BASE" ] || return 0
    require_commands readlink
    if ! base=$(readlink -m "$CLANGD_INSTALL_BASE"); then
        echo "Error: clangd の導入先を解決できません。" >&2
        return 1
    fi
    if [ -L "$CLANGD_BIN_DIR/clangd" ]; then
        # -m は本体が欠けたリンクにも対応し、相対リンクも正規化する。
        if ! active=$(readlink -m "$CLANGD_BIN_DIR/clangd"); then
            echo "Error: clangd のリンク先を解決できません。" >&2
            return 1
        fi
    fi
    for dir in "$CLANGD_INSTALL_BASE"/clangd_*; do
        if [ ! -d "$dir" ] || [ -L "$dir" ]; then
            continue
        fi
        name=${dir##*/}
        [[ "$name" =~ ^clangd_[0-9]+\.[0-9]+\.[0-9]+$ ]] || continue
        if [ ! -f "$dir/$CLANGD_OWNED_MARKER" ] || [ -L "$dir/$CLANGD_OWNED_MARKER" ]; then
            continue
        fi
        if [ "$active" = "$base/$name/bin/clangd" ]; then
            [ "$mode" = all ] || continue
            if ! entry_target=$(readlink "$CLANGD_BIN_DIR/clangd"); then
                echo "Error: clangd の元のリンク値を取得できません。" >&2
                return 1
            fi
            if ! rm -f "$CLANGD_BIN_DIR/clangd"; then
                echo "Error: clangd の実行リンクを削除できません。" >&2
                return 1
            fi
            link_removed=yes
        fi
        if ! rm -rf "${dir:?}"; then
            if [ "$link_removed" = yes ]; then
                if ! ln -s "$entry_target" "$CLANGD_BIN_DIR/clangd"; then
                    echo "Error: clangd の入口リンクを復元できません。" >&2
                fi
            fi
            echo "Error: clangd の所有版 $name を削除できません。" >&2
            return 1
        fi
        link_removed=no
        echo "Removed clangd: $name"
    done
    # 手動配置や不明なファイルが残る場合は、導入先ディレクトリごと保持する。
    if ! rmdir --ignore-fail-on-non-empty "$CLANGD_INSTALL_BASE"; then
        echo "Error: clangd の空の導入先を削除できません。" >&2
        return 1
    fi
)

uninstall_clangd() {
    require_linux
    cleanup_clangd all
}

##### 関連パッケージインストール #####
# GUI_PACKAGES を入れるかどうかだけが分岐点になる。gtk3 / lucid / pgtk の間に
# パッケージの差は無いため、実質は no かそれ以外かの二値である。
setup_env() {
    local gui="${1:-gtk3}"
    validate_gui_toolkit "$gui"

    # gcc は build-essential で導入する対象そのものなので事前チェックに含めない。
    # 順序は macOS ガード → sudo/apt 系の確認 → build-essential → gcc 検出。
    require_linux
    require_commands sudo apt-get apt-cache

    echo "Setting up Emacs environment..."

    export DEBIAN_FRONTEND=noninteractive # apt-get の対話的な質問を抑える

    sudo apt-get update

    ##### Emacs インストール時に必要なパッケージのインストール

    ### 両方の環境 (GUI & TUI) で必要なもの
    ## 必須（build-essential を先にインストールして GCC を確保）
    sudo apt-get install -y build-essential autoconf automake texinfo git libtool wget

    ## GCC バージョン検出（libgccjit 用）
    # gcc は build-essential でここまでに入る。事前チェックには含めない。
    local GCC_VERSION
    GCC_VERSION=$(gcc -dumpversion | cut -d. -f1)
    echo "Detected GCC version: $GCC_VERSION"

    # libgccjit は gcc とバージョンを揃える必要がある。
    # 欠落したまま続行すると install_emacs の --with-native-compilation が
    # 無条件のため、setup の成功が後のビルド失敗に化ける。ここで止める。
    # apt-cache policy は知らないパッケージには何も出さずに 0 で終わるため、
    # 出力の有無が判定になる。ここを grep -q へパイプしてはならない。読み手が
    # 先に終了して apt-cache が SIGPIPE で 141 になり、pipefail が拾って
    # 実在するのに「見つかりません」へ倒れる。取得と判定を分ける。
    local GCCJIT_POLICY
    GCCJIT_POLICY=$(apt-cache policy "libgccjit-${GCC_VERSION}-dev" 2>/dev/null) \
        || GCCJIT_POLICY=""   # 取得失敗は空扱いにして下の判定を失敗側へ倒す
    if [[ "$GCCJIT_POLICY" != libgccjit-* ]]; then
        echo "Error: libgccjit-${GCC_VERSION}-dev が見つかりません。" >&2
        echo "       --with-native-compilation には gcc と同じバージョンの libgccjit が必要です。" >&2
        echo "       利用可能な候補:" >&2
        apt-cache search '^libgccjit-[0-9]+-dev$' >&2 || true
        exit 1
    fi

    ## 推奨
    local COMMON_PACKAGES=(
        pkg-config                      # C/C++ プロジェクトのライブラリ依存管理ツール
        "libgccjit-${GCC_VERSION}-dev"  # Emacs Lisp のネイティブコンパイル用
        libgnutls28-dev                 # TLS (HTTPS/SSL) サポート。GUI 非依存
        libsqlite3-dev                  # SQLite バックエンド (Org-roam など)
        libtree-sitter-dev              # Tree-sitter (シンタックスハイライト)
        libxml2-dev                     # XML パース (shr.el, EWW)
        libdbus-1-dev                   # DBus 通信用ライブラリ
        zlib1g zlib1g-dev               # 圧縮ライブラリ (gzip など)
        libacl1-dev                     # POSIX ACL（アクセス制御リスト)サポート
        libp11-kit-dev                  # GnuTLS が証明書ストアを扱うための共通ライブラリ
    )

    ### GUI (X11/GTK) で必要なもの
    local GUI_PACKAGES=(
        ## 必須
        libgtk-3-dev                    # GTK3 ベースの GUI サポート
        libfreetype6-dev                # フォントサポート
        libotf-dev                      # Opentype フォント処理のサポート
        adwaita-icon-theme              # GUI のアイコンテーマ
        hicolor-icon-theme              # GUI のアイコンテーマ
        gnome-icon-theme                # GUI のアイコンテーマ
        # X11 関連
        libx11-dev                      # X Window System の基本ライブラリ
        libxmu-dev                      # X11 のユーティリティライブラリ
        xorg-dev                        # X11 開発パッケージ
        libxfixes-dev                   # X11 の細かい修正拡張
        libxft-dev                      # フォント描画サポート
        libxkbcommon-dev                # キーボード入力処理
        libxrandr-dev                   # 画面サイズ変更のサポート
        libxt-dev                       # X Toolkit サポート
        ## 推奨
        libjpeg-dev                     # JPEG 画像のサポート
        libgif-dev                      # GIF 画像のサポート
        libpng-dev                      # PNG 画像のサポート
        libtiff-dev                     # TIFF 画像のサポート
        librsvg2-dev                    # SVG 画像のサポート
        libxpm-dev                      # XPM 画像のサポート
        libxaw7-dev                     # Xaw3d 用 (GUI の一部)
        libharfbuzz-dev                 # 高品質なフォントレンダリング
        libxcomposite-dev               # GTK3 での合成描画
        libmagickwand-dev               # ImageMagick の C API
        libxi-dev                       # 入力拡張 (XInput) 用のライブラリ
        libcairo2-dev                   # 2D グラフィックス (cairo 描画)
        liblcms2-dev                    # カラーマネジメント
        libwebp-dev                     # WebP 画像サポート
        # GTK 開発ライブラリの追加分
        libgtk-4-dev                    # GTK4（PGTK の指定自体は --with-pgtk）
    )

    ### ターミナル (TUI) で必要なもの
    local TUI_PACKAGES=(
        ## 必須
        libncurses-dev                  # ターミナルでのテキスト UI 提供ライブラリ
        libgpm-dev                      # General Purpose Mouse による端末でのマウスサポート
        ## 推奨
        libjansson-dev                  # JSON パース (LSP・eglot 用)
    )

    ##### Emacs 利用時に必要なパッケージのインストール
    local EMACS_TOOL_PACKAGES=(
        clang libclang-dev              # Clang 用
        elpa-color-theme-modern         # カラーテーマ用
        fonts-ricty-diminished          # フォント用
        global                          # GTAGS (ソースコード検索ツール)
        cmigemo                         # Migemo (ローマ字で日本語検索)
        mozc-server emacs-mozc-bin      # Mozc (日本語入力。straight が入れるのは mozc.el だけ)
        ripgrep                         # ripgrep (consult-ripgrep と xref の検索経路)
        hunspell hunspell-en-us         # Hunspell (スペルチェック)
        aspell aspell-en                # Aspell (スペルチェック)
        cmake llvm                      # CMake と LLVM（irony-install-server 用）
        pandoc                          # Pandoc (Markdown 用)
    )

    sudo apt-get install -y "${COMMON_PACKAGES[@]}"
    if [ "$gui" = no ]; then
        echo "GUI パッケージをスキップします (--gui no)。"
    else
        sudo apt-get install -y "${GUI_PACKAGES[@]}"
    fi
    sudo apt-get install -y "${TUI_PACKAGES[@]}"
    sudo apt-get install -y "${EMACS_TOOL_PACKAGES[@]}"
    setup_clangd

    # C/C++ の tree-sitter 文法もここで導入する。ただし新規マシンでは --setup の
    # 時点で Emacs が未ビルドなのが普通なので、前提が揃うときだけ実行し、
    # 揃わなければ次の手順を案内して続行する（--setup 自体は失敗させない）。
    if treesit_prereqs_ready_p; then
        setup_treesit
    else
        echo "tree-sitter 文法の導入をスキップします (tree-sitter 有効な Emacs 30 以降と git が必要です)。"
        echo "       Emacs の導入後に ./emacs-setup.sh --setup-treesit を実行してください。"
    fi

    echo "Emacs setup-env complete."
}

##### tree-sitter 文法の導入 #####
# 文法の取得元・固定タグ・導入先は $TREESIT_LIB が正本であり、ここへ複製しない。
# use-package と straight に依存しないライブラリなので、パッケージを 1 つも
# 導入していない環境でも単体ロードできる。
# early-init.el を読むのはパスヘルパーと eln-cache のリダイレクトを通すためである
# （読まないと native-comp の生成物がリポジトリ直下の eln-cache/ へ落ちる）。
setup_treesit() {
    require_commands emacs git
    if [ ! -f "$TREESIT_LIB" ]; then
        echo "Error: $TREESIT_LIB が見つかりません。" >&2
        exit 1
    fi

    echo "Installing tree-sitter grammars (C/C++) ..."
    if ! EMACS_SETUP_USER_DIR="$EMACS_DIR" emacs --batch \
        --eval '(setq my/treesit-setup-only t)' \
        --eval '(setq user-emacs-directory (file-name-as-directory (getenv "EMACS_SETUP_USER_DIR")))' \
        -l "$EMACS_DIR/early-init.el" \
        -l "$TREESIT_LIB" \
        -f my/treesit-install-c-grammars; then
        echo "Error: tree-sitter 文法の導入に失敗しました。" >&2
        exit 1
    fi
}

# --setup から呼ぶ前提チェック。文法のビルドには git と C コンパイラが要り、
# 導入には tree-sitter 有効ビルドかつ Emacs 30 以降が要る。
# treesit-install-language-grammar が導入先 (OUT-DIR) を受け取るのは 30 以降で、
# 29 以前で呼ぶと引数エラーになる（Ubuntu 24.04 の既定は 29 系）。
# 判定は func-arity で行う。autoload のまま解決できるため treesit.el をロードせず、
# -Q と併せて Lisp を一切読まないので eln-cache も生成されない。
treesit_prereqs_ready_p() {
    [ -f "$TREESIT_LIB" ] || return 1
    command -v emacs >/dev/null 2>&1 || return 1
    command -v git >/dev/null 2>&1 || return 1
    emacs --batch -Q --eval \
        '(kill-emacs (if (and (fboundp (quote treesit-available-p))
                              (treesit-available-p)
                              (fboundp (quote treesit-install-language-grammar))
                              (>= (cdr (func-arity (quote treesit-install-language-grammar))) 2))
                         0 1))' \
        >/dev/null 2>&1 || return 1
    return 0
}

##### インストール可能な Emacs バージョンを取得 #####
# 標準入力の HTML からバージョンを抽出する。ネットワークに依存しないため
# fixture を使ったオフラインテストができる。
#
# 正規表現の要点:
#   - \K と先読みを使う。grep -oP は capture group を出力へ反映しないため、
#     グループ化しても "30.2.tar.gz" のように余計な文字が残ってしまう。
#   - .tar.gz へ直結する形だけを許す。emacs-21.4a のような文字サフィックス版を
#     "21.4" と誤抽出すると、どのミラーにも存在しない幽霊バージョンが一覧に出る。
#     validate_version も英字付きを弾くため、一覧から除外するのが整合する。
parse_emacs_version_list() {
    local versions
    # 途中で失敗した場合は、既に得られた版も一覧として出力しない。
    versions=$(grep -oP 'emacs-\K[0-9]+\.[0-9]+(?:\.[0-9]+)?(?=\.tar\.gz)' \
        | sort -V | uniq) || return 1
    if [ -z "$versions" ]; then
        return 1
    fi
    printf '%s\n' "$versions"
}

list_emacs_versions() {
    require_commands curl grep sort
    echo "Fetching available Emacs versions..." >&2
    local html
    if ! html=$(curl -sf --connect-timeout 10 --max-time 60 "$EMACS_SETUP_INDEX_URL"); then
        echo "Error: バージョン一覧の取得に失敗しました。" >&2
        exit 1
    fi
    if ! printf '%s\n' "$html" | parse_emacs_version_list; then
        echo "Error: バージョン情報を抽出できませんでした（ページ形式が変わった可能性があります）。" >&2
        exit 1
    fi
}

##### tarball の取得 #####
# ミラーで失敗したら upstream へ 1 回だけフォールバックする。
# 404 は「そのホストに存在しない」ことを意味するため同一ホストへは再試行しない。
#
# ダウンロードは .part へ書いてから mv で確定させる。中断すると途中まで
# 書かれたファイルが残り、次回以降の [ -f "$tar_file" ] がそれを完全な
# アーカイブとみなして展開に失敗し続けるため。
#
# HTTP 成功でもエラーページや別の版を受け取ることがある。
valid_emacs_tarball() {
    tar -tzf "$1" "$2/autogen.sh" >/dev/null 2>&1
}

download_emacs_tarball() {
    local tar_file="$1" source
    local part="$tar_file.part" root="${tar_file%.tar.gz}"

    if [ -f "$tar_file" ] && valid_emacs_tarball "$tar_file" "$root"; then
        return 0
    fi

    for source in "$EMACS_SETUP_MIRROR_URL" "$EMACS_SETUP_UPSTREAM_URL"; do
        rm -f "$part"
        if wget --timeout=30 --tries=2 -O "$part" "$source/$tar_file" &&
            valid_emacs_tarball "$part" "$root"; then
            if mv_replace_file "$part" "$tar_file"; then
                return 0
            fi
            rm -f "$part"
            echo "Error: ダウンロード結果の確定に失敗しました。" >&2
            exit 1
        fi
        echo "Warning: $tar_file の取得または検証に失敗しました。" >&2
    done
    rm -f "$part"
    echo "Error: ダウンロードに失敗しました（ミラー・upstream 共に失敗）。" >&2
    exit 1
}

# 別のソースツリーや共有先のパッケージを変更しない。切れたリンクも残す。
require_unlinked_path() {
    if [ -L "$1" ]; then
        echo "Error: $1 が symlink のため操作を中止します。" >&2
        exit 1
    fi
}

##### Emacs インストール #####
# 参考: https://myemacs.readthedocs.io/ja/latest/build.html
install_emacs() {
    require_linux
    require_commands wget tar make nproc

    local VERSION="$1"
    local GUI="${2:-gtk3}"  # GUIオプション、デフォルトは gtk3
    [ -z "$VERSION" ] && { echo "Error: No Emacs version specified." >&2; usage; }
    # ダウンロードや展開より前に検証する。後段で弾くと、ソースツリーが残った状態で
    # 失敗し、次回の正しい install まで拒否されてしまう。
    validate_gui_toolkit "$GUI"
    require_unlinked_path "$EMACS_SRC_DIR"
    [ -d "$EMACS_SRC_DIR" ] && { echo "ソースツリーが残っています。先に $0 --uninstall を実行してください。" >&2; exit 1; }

    # 空の並列数で make -j を実行すると、同時ジョブ数が無制限になる。
    local jobs
    if ! jobs="$(nproc)" || [[ ! "$jobs" =~ ^[1-9][0-9]*$ ]]; then
        echo "Error: nproc から有効なビルド並列数を取得できません。" >&2
        exit 1
    fi

    echo "Installing Emacs $VERSION ..."

    # ソースコード取得
    mkdir -p "$DL_DIR"
    cd "$DL_DIR"
    TAR_FILE="emacs-$VERSION.tar.gz"
    download_emacs_tarball "$TAR_FILE"

    # 展開やビルドの失敗後に --uninstall が既存のツールを消さないようにする。
    mkdir "$EMACS_SRC_DIR"
    if ! touch "$EMACS_SRC_DIR/.build-only"; then
        rmdir "$EMACS_SRC_DIR"
        exit 1
    fi
    tar xf "$TAR_FILE" --transform="s/^emacs-$VERSION/emacs/"

    # ビルドとインストール
    cd "$EMACS_SRC_DIR"
    ./autogen.sh

    local -a CONFIG_OPTS=(
        "--prefix=$EMACS_INSTALL_PREFIX"
        "--with-native-compilation"
        "--with-tree-sitter"
        "--with-modules"
        "--without-pop"
    )
    case "$GUI" in
        gtk3)
            CONFIG_OPTS+=("--with-x" "--with-x-toolkit=gtk3")
            ;;
        lucid)
            CONFIG_OPTS+=("--with-x" "--with-x-toolkit=lucid")
            ;;
        pgtk)
            CONFIG_OPTS+=("--with-pgtk")
            ;;
        no)
            CONFIG_OPTS+=("--without-x")
            ;;
        *)
            validate_gui_toolkit "$GUI"  # ここへは来ないが、値の集合を一箇所に保つ
            ;;
    esac
    ./configure "${CONFIG_OPTS[@]}"
    make -j"$jobs"
    rm "$EMACS_SRC_DIR/.build-only"
    make install

    verify_installed_emacs "$VERSION"
}

##### インストール結果の検証 #####
# configure / make / make install が成功しても、生成物が起動しない、
# native-comp が無効、といった状態はあり得る。使えないインストールを
# 成功と報告しないため、検証に失敗したら非ゼロで終了する。
#
# ソースツリーは残す。調査と再ビルドができるようにするためだが、
# install_emacs は [ -d "$EMACS_SRC_DIR" ] で拒否するので、
# 再インストールには --uninstall が要る旨を案内する。
verify_installed_emacs() {
    local version="$1"
    local emacs_bin="$EMACS_INSTALL_PREFIX/bin/emacs"
    local failed=no

    if ! "$emacs_bin" --version >/dev/null 2>&1; then
        echo "Error: インストールした Emacs を起動できません ($emacs_bin)。" >&2
        failed=yes
    # (princ (native-comp-available-p)) は nil でも終了コード 0 になるため、
    # elisp 側で終了コードを立てる。-Q でサイト設定を読まず、
    # 保存先をまだ設定していない段階でのキャッシュ生成も避ける。
    elif ! "$emacs_bin" --batch -Q \
            --eval '(kill-emacs (if (native-comp-available-p) 0 1))' >/dev/null 2>&1; then
        echo "Error: native-comp が有効になっていません。" >&2
        failed=yes
    fi

    if [ "$failed" = yes ]; then
        echo "       ビルドツリーは $EMACS_SRC_DIR に残してあります。" >&2
        echo "       再インストールするには先に $0 --uninstall を実行してください。" >&2
        exit 1
    fi

    echo "Emacs $version installation complete."
}

##### Emacs アンインストール #####
# make uninstall が失敗したときに削除する既知のインストール成果物。
# ディレクトリ削除だけでは emacsclient / etags / ctags / ebrowse や
# man・info が残るため、名前を列挙して掃除する。
uninstall_fallback_cleanup() {
    local prefix="$EMACS_INSTALL_PREFIX"
    local name info_name

    for name in emacs emacsclient etags ctags ebrowse; do
        rm -f "$prefix/bin/$name"
        rm -f "$prefix/share/man/man1/$name.1" "$prefix/share/man/man1/$name.1.gz"
    done
    # バックアップや個人用ラッパーを残し、導入可能な版名に一致するものだけ消す。
    for name in "$prefix"/bin/emacs-[0-9]*; do
        if is_emacs_version "${name##*/emacs-}" && { [ -f "$name" ] || [ -L "$name" ]; }; then
            rm -f "$name"
        fi
    done

    # info/dir は他のソフトウェアと共用する索引。ソースにも同名のファイルが
    # あるため、導入対象のマニュアル・分割文書と画像だけを削除する。
    if [ -d "$EMACS_SRC_DIR/info" ]; then
        for info_name in "$EMACS_SRC_DIR"/info/*; do
            [ -f "$info_name" ] || continue
            info_name="${info_name##*/}"
            if [[ "$info_name" =~ \.info(-[0-9]+)?$ ]]; then
                rm -f "$prefix/share/info/$info_name" "$prefix/share/info/$info_name.gz"
            elif [[ "$info_name" = *.jpg || "$info_name" = *.png ]]; then
                rm -f "$prefix/share/info/$info_name"
            fi
        done
    fi
}

uninstall_emacs() {
    require_unlinked_path "$EMACS_SRC_DIR"
    echo "Uninstalling Emacs..."
    [ ! -d "$EMACS_SRC_DIR" ] && { echo "No Emacs installation found."; exit 0; }
    require_unlinked_path "$EMACS_SRC_DIR/.build-only"
    if [ -f "$EMACS_SRC_DIR/.build-only" ]; then
        rm -rf "${EMACS_SRC_DIR:?}"
        echo "未導入のソースツリーを削除しました。"
        return 0
    fi
    # 同名の別ディレクトリで make uninstall や失敗時の削除を実行しない。
    require_unlinked_path "$EMACS_SRC_DIR/src"
    local file
    for file in "$EMACS_SRC_DIR/Makefile" "$EMACS_SRC_DIR/src/emacs.c"; do
        if [ ! -f "$file" ] || [ ! -s "$file" ] || [ -L "$file" ]; then
            echo "Error: $file を確認できません。$EMACS_SRC_DIR の内容を確認し、手動で退避してください。" >&2
            exit 1
        fi
    done

    # make uninstall の失敗で処理を止めない。止めるとソースツリーが残り、
    # install_emacs の [ -d "$EMACS_SRC_DIR" ] に阻まれて install も uninstall も
    # 通らない状態になる。失敗は終了コードで伝える。
    local rc=0
    ( cd "$EMACS_SRC_DIR" && make uninstall ) || rc=$?

    if [ "$rc" -ne 0 ]; then
        echo "Warning: make uninstall が失敗しました (exit=$rc)。既知の成果物を削除します。" >&2
        uninstall_fallback_cleanup
    fi

    # make uninstall で削除されないディレクトリの手動削除
    rm -rf "${EMACS_INSTALL_PREFIX:?}"/{bin,share,libexec,lib,include}/emacs

    rm -rf "${EMACS_SRC_DIR:?}"

    if [ "$rc" -ne 0 ]; then
        echo "Error: アンインストールは不完全な可能性があります。$EMACS_INSTALL_PREFIX 配下を手動で確認してください。" >&2
        exit 1
    fi

    echo "Emacs uninstallation complete."
}

##### 再作成できるキャッシュと一時ファイルだけの削除 #####
clean_cache() {
    # state・backup・packages には触れない。Emacs を終了してから実行する。
    if [ -L "$VAR_DIR" ]; then
        echo "Skipping $VAR_DIR (symlink)." >&2
        return
    fi
    local directory
    for directory in "$VAR_DIR/cache" "$VAR_DIR/tmp"; do
        if [ -L "$directory" ]; then
            echo "Skipping $directory (symlink)." >&2
        elif [ -d "$directory" ]; then
            echo "Removing $directory ..."
            rm -rf "${directory:?}"
        fi
    done
    echo "Emacs cache cleanup complete."
}

##### Emacs クリーンアップ（パッケージを除外） #####
clean() {
    echo "Cleaning Emacs auto created files (excluding packages)..."
    # var/ を別の場所へ symlink している構成では、リンクは利用者が意図して張ったものと
    # みなし削除しない（rm -rf は参照先を辿らずリンク自体を消し、配置が黙って元に戻る）。
    if [ -L "$VAR_DIR" ]; then
        echo "Skipping $VAR_DIR (symlink)." >&2
    elif [ -d "$VAR_DIR" ]; then
        echo "Removing $VAR_DIR ..."
        rm -rf "$VAR_DIR"
    fi
    # early-init.el を読まない emacs --batch は startup-redirect-eln-cache を
    # 通らないため、既定の $EMACS_DIR/eln-cache/ へ書く。本設定の正規の保存先は
    # var/cache/eln-cache/ なので、置き場所の誤りとしてここで回収する。
    # symlink は利用者が意図して張ったものとみなし、削除せず残す
    # （rm -rf は参照先を辿らずリンク自体を消すため、黙って消すと復旧できない）。
    if [ -L "$STRAY_ELN_DIR" ]; then
        echo "Skipping $STRAY_ELN_DIR (symlink)." >&2
    elif [ -d "$STRAY_ELN_DIR" ]; then
        echo "Removing $STRAY_ELN_DIR ..."
        rm -rf "${STRAY_ELN_DIR:?}"
    fi
    cleanup_clangd old
    echo "Emacs clean complete."
}

##### Emacs 完全クリーンアップ（パッケージ含む） #####
clean_all() {
    require_unlinked_path "$LOADS_DIR"
    echo "Cleaning all Emacs-related files, including packages..."
    clean
    if [ -d "$LOADS_DIR/$PACKAGE_DIR" ]; then
        echo "Removing $LOADS_DIR/$PACKAGE_DIR ..."
        rm -rf "${LOADS_DIR:?}/${PACKAGE_DIR:?}"
    fi
    cleanup_clangd all
    echo "Emacs full clean complete."
}

##### パッケージビルド #####
# straight-rebuild-all は変更検出を経由せず全パッケージを無条件に再ビルドし、
# ビルドキャッシュの mtime も更新する。このため --extract-package の後に
# 手動の straight-check-all は要らない。
# 【根拠の限界】これは straight.el の実装読解に基づく判断で、動的検証はしていない。
# 想定と違っていた場合は M-x straight-check-all の手動実行で回復できる。
run_package_build() {
    local marker="$1" result
    # init-loader が捕捉した起動エラーも失敗にする。診断本文は出力しない。
    EMACS_SETUP_USER_DIR="$EMACS_DIR" EMACS_SETUP_BUILD_COMPLETE="$marker" emacs --batch \
        --eval '(setq user-emacs-directory (file-name-as-directory (getenv "EMACS_SETUP_USER_DIR")))' \
        -l "$EMACS_DIR/early-init.el" \
        -l "$EMACS_DIR/init.el" \
        --eval '(unless (condition-case nil
                            (and (fboundp (quote init-loader-error-log))
                                 (equal (init-loader-error-log) ""))
                          (error nil))
                  (message "Error: 起動設定の検証に失敗したため、リビルドを中止します。")
                  (kill-emacs 1))' \
        -f straight-rebuild-all \
        --eval '(with-temp-file (getenv "EMACS_SETUP_BUILD_COMPLETE") (insert "ok"))' || return 1
    # 起動設定やビルド処理が (kill-emacs 0) で終了しても、旧ツリーを消さない。
    if ! result="$(<"$marker")" || [ "$result" != ok ]; then
        echo "Error: リビルドの完了を確認できません。" >&2
        return 1
    fi
}

# tar は指定された symlink の参照先を収録しない。作成・展開のどちらでも
# 必須項目の実体を確かめる。各パッケージの内部リンクはそのまま扱う。
validate_package_targets() {
    local base="$1" file
    if [ -L "$base/$PACKAGE_REPOS" ] || [ ! -d "$base/$PACKAGE_REPOS" ]; then
        echo "Error: $PACKAGE_REPOS には実体のあるディレクトリが必要です。" >&2
        return 1
    fi
    if [ -L "$base/$PACKAGE_REPOS/straight.el" ]; then
        echo "Error: straight.el のリンク先は収録できません。" >&2
        return 1
    fi
    for file in "$PACKAGE_LOCKFILE" "$PACKAGE_REPOS/straight.el/bootstrap.el"; do
        if [ -L "$base/$file" ] || [ ! -f "$base/$file" ] || [ ! -s "$base/$file" ]; then
            echo "Error: $file には空でない通常ファイルが必要です。" >&2
            return 1
        fi
    done
}

##### パッケージディレクトリの圧縮 #####
# 一時ファイルの後始末は EXIT トラップで行う。RETURN トラップは exit や
# errexit による終了で発火せず、まさに漏れる経路を塞げない。
# トラップをサブシェルへ閉じ込め、他のアクションのトラップと干渉させない。
packing_package() {
    require_commands tar mktemp

    if [ ! -d "$LOADS_DIR/$PACKAGE_DIR" ]; then
        echo "Error: Package directory does not exist. Skipping archive." >&2
        exit 1
    fi

    if ! validate_package_targets "$LOADS_DIR"; then
        echo "Error: アーカイブを作成しません。" >&2
        exit 1
    fi

    (
        echo "Archiving package directory..."

        tmp_archive="$(mktemp "$EMACS_DIR/.package-XXXXXX.tar.gz")"
        trap 'rm -f "$tmp_archive"' EXIT
        if ! tar -czf "$tmp_archive" -C "$LOADS_DIR" "$PACKAGE_REPOS" "$PACKAGE_LOCKFILE"; then
            echo "Error: Archive creation failed." >&2
            exit 1
        fi
        mv_replace_file "$tmp_archive" "$PACKAGE_ARCHIVE"
        echo "Package directory archived as $PACKAGE_ARCHIVE"
    )
}

##### 展開の補助 #####
# 宛先が既存ディレクトリのとき、その中へ移動せず失敗させる。
# GNU mv の -T が使えるならそれを、無ければ事前確認で代替する。
mv_replace() {
    if mv --version >/dev/null 2>&1; then
        mv -T "$1" "$2"
    else
        if [ -e "$2" ] || [ -L "$2" ]; then
            return 1
        fi
        mv "$1" "$2"
    fi
}

# 通常ファイル・symlink の原子的な更新。ディレクトリ移動とは契約を分ける。
mv_replace_file() {
    if [ -d "$2" ] && [ ! -L "$2" ]; then
        return 1
    fi
    if mv --version >/dev/null 2>&1; then
        mv -Tf "$1" "$2"
    elif [ -L "$2" ]; then
        # BSD mv の -h はディレクトリを指す symlink を辿らず置換する。
        mv -fh "$1" "$2"
    else
        mv -f "$1" "$2"
    fi
}

# 退避したツリーを元へ戻す。退避していなければ何もしない。
extract_rollback() {
    local backup="$1" live="$2" had_live="$3"
    [ "$had_live" = yes ] || return 0
    if mv_replace "$backup" "$live"; then
        echo "       既存のパッケージを復元しました。" >&2
    else
        echo "       復元にも失敗しました。$backup を手動で $live へ戻してください。" >&2
    fi
}

##### パッケージディレクトリの展開 #####
# アーカイブが壊れていても既存パッケージを失わないよう、検証後に入れ替える。
#
#   フェーズ A: 一時ディレクトリへ展開し、内容を検証する（既存ツリーは無変更）
#   フェーズ B: 既存ツリーを退避して入れ替える（失敗したら復元を試みる）
#   フェーズ C: ビルドする（失敗時は新ツリーと復旧用の .bak を残す）
#
# 一時ディレクトリは $LOADS_DIR 配下へ作る。別ファイルシステムだと
# フェーズ B の rename が跨げないため。
extract_package() (
    require_unlinked_path "$LOADS_DIR"
    require_commands tar mktemp

    local live="$LOADS_DIR/$PACKAGE_DIR"
    local backup="$LOADS_DIR/$PACKAGE_DIR.bak"
    local staging staged build_marker had_live=no

    if [ ! -f "$PACKAGE_ARCHIVE" ]; then
        echo "Error: Archive file $PACKAGE_ARCHIVE not found." >&2
        exit 1
    fi

    # run_package_build へ到達できないのに既存ツリーを消してしまわないよう、
    # 削除を始める前に emacs の存在を確認する。
    if ! command -v emacs >/dev/null 2>&1; then
        echo "Error: emacs が見つかりません。展開前に中止します。" >&2
        exit 1
    fi

    # 壊れた symlink は -e が偽になるため -L も見る。
    if [ -e "$backup" ] || [ -L "$backup" ]; then
        echo "Error: $backup が残っています。前回の復元が完了していない可能性があります。" >&2
        echo "       内容を確認し、手動で退避または削除してから再実行してください。" >&2
        exit 1
    fi

    ##### フェーズ A: 展開と検証 #####
    echo "Extracting package directory..."
    mkdir -p "$LOADS_DIR"
    staging="$(mktemp -d "$LOADS_DIR/.extract-XXXXXX")"
    # サブシェル内で終了処理を行い、HOME に引用符があっても値として扱う。
    trap 'rm -rf "$staging"' EXIT

    if ! tar -xzf "$PACKAGE_ARCHIVE" -C "$staging"; then
        echo "Error: アーカイブの展開に失敗しました。既存のパッケージは変更していません。" >&2
        exit 1
    fi

    staged="$staging/$PACKAGE_DIR"
    # 展開物は親のリンク経由で一時ディレクトリ外の実体を参照してはならない。
    if [ -L "$staged" ] || [ -L "$staged/versions" ] || ! validate_package_targets "$staging"; then
        echo "Error: アーカイブの構成が不正です。既存のパッケージは変更していません。" >&2
        exit 1
    fi

    # 展開物に含まれない空の完走印を用意し、一時ディレクトリと一緒に回収する。
    build_marker="$(mktemp "$staging/.rebuild-XXXXXX")"

    ##### フェーズ B: 入れ替え #####
    if [ -e "$live" ] || [ -L "$live" ]; then
        had_live=yes
        if ! mv_replace "$live" "$backup"; then
            echo "Error: 既存パッケージの退避に失敗しました。既存のパッケージは変更していません。" >&2
            exit 1
        fi
    fi

    if ! mv_replace "$staged" "$live"; then
        echo "Error: パッケージの配置に失敗しました。" >&2
        extract_rollback "$backup" "$live" "$had_live"
        exit 1
    fi

    # mv は宛先が既存ディレクトリだとその中へ移動する。退避後に別プロセスが
    # $live を作り直していると入れ子になったまま「成功」してしまい、
    # 最後に .bak（元ツリー）を消してデータを失う。配置結果を検査する。
    if [ -e "$live/$PACKAGE_DIR" ]; then
        echo "Error: 配置結果が入れ子になっています（$live/$PACKAGE_DIR）。" >&2
        echo "       別プロセスが同時に $live を操作した可能性があります。" >&2
        rm -rf "${live:?}/${PACKAGE_DIR:?}"
        extract_rollback "$backup" "$live" "$had_live"
        exit 1
    fi
    echo "Package directory extracted to $live"

    # eln-cache は展開したパッケージと対応しないため破棄する。
    # var/state と var/backup はユーザーデータなので残す。
    # 旧配置が残る場合も、次の起動で古い eln を再移行しないよう除く。
    local cache_dir
    for cache_dir in "$VAR_DIR/cache/eln-cache" "$VAR_DIR/package/eln-cache" "$VAR_DIR/packages/eln-cache"; do
        # 末端だけでなく var とその直下のリンクも越えて削除しない。
        if [ -L "$VAR_DIR" ] || [ -L "${cache_dir%/*}" ] || [ -L "$cache_dir" ]; then
            echo "Skipping $cache_dir (symlink)." >&2
        elif [ -d "$cache_dir" ]; then
            echo "Removing $cache_dir ..."
            rm -rf "${cache_dir:?}"
        fi
    done

    ##### フェーズ C: ビルド #####
    echo "Running package build..."
    if ! run_package_build "$build_marker"; then
        echo "Error: パッケージのビルドに失敗しました。" >&2
        if [ "$had_live" = yes ]; then
            echo "       展開したパッケージは配置済みです。元へ戻すには次を実行してください。" >&2
            # 空白や引用符を含む HOME でも、そのまま実行できる引数として表示する。
            printf '         rm -rf %q\n' "$live" >&2
            printf '         mv %q %q\n' "$backup" "$live" >&2
        else
            echo "       復元対象の旧パッケージはありません。" >&2
        fi
        exit 1
    fi

    if [ "$had_live" = yes ]; then
        rm -rf "${backup:?}"
    fi
)

##### メイン処理 #####
[ $# -eq 0 ] && { echo "Error: No action specified." >&2; usage; }
ACTION="$1"; shift
# 引数の誤りは削除・通信などの副作用を始める前に拒否する。
case "$ACTION" in
    -s|--setup|-i|--install) ;;
    *)
        if [ "$#" -ne 0 ]; then
            echo "Error: $ACTION は追加引数を受け付けません。" >&2
            exit 1
        fi
        ;;
esac
case "$ACTION" in
    -s|--setup)
        SETUP_GUI="gtk3"  # 既定は現状どおり GUI パッケージも入れる
        while [[ $# -gt 0 ]]; do
            case "$1" in
                -g|--gui)
                    if [[ $# -lt 2 || -z "$2" || "$2" == -* ]]; then
                        echo "Error: --gui requires a value (gtk3, lucid, pgtk, no)." >&2
                        exit 1
                    fi
                    SETUP_GUI="$2"
                    shift 2
                    ;;
                *)
                    echo "Error: Unknown option '$1' for --setup." >&2
                    usage
                    ;;
            esac
        done
        setup_env "$SETUP_GUI"
        ;;
    -n|--setup-node)      setup_node ;;
    -t|--setup-treesit)   setup_treesit ;;
    --uninstall-node)     uninstall_node ;;
    --uninstall-clangd)   uninstall_clangd ;;
    -l|--list)            list_emacs_versions ;;
    -i|--install)
        EMACS_VERSION=""
        GUI_TOOLKIT="gtk3"  # デフォルト GUI

        while [[ $# -gt 0 ]]; do
            case "$1" in
                -g|--gui)
                    if [[ $# -lt 2 || -z "$2" || "$2" == -* ]]; then
                        echo "Error: --gui requires a value (gtk3, lucid, pgtk, no)." >&2
                        exit 1
                    fi
                    GUI_TOOLKIT="$2"
                    shift 2
                    ;;
                -*)
                    echo "Error: Unknown option '$1' for --install." >&2
                    usage
                    ;;
                *)
                    if [[ -n "$EMACS_VERSION" ]]; then
                        echo "Error: Multiple version arguments specified ('$EMACS_VERSION' and '$1')." >&2
                        exit 1
                    fi
                    EMACS_VERSION="$1"
                    shift
                    ;;
            esac
        done

        if [ -z "$EMACS_VERSION" ]; then
            echo "Error: No Emacs version specified for install." >&2
            usage
        fi
        validate_version "$EMACS_VERSION"

        install_emacs "$EMACS_VERSION" "$GUI_TOOLKIT"
        ;;
    -u|--uninstall)       uninstall_emacs ;;
    --clean-cache)       clean_cache ;;
    -c|--clean)           clean ;;
    -C|--clean-all)       clean_all ;;
    -p|--packing-package) packing_package ;;
    -x|--extract-package) extract_package ;;
    -h|--help)            usage 0 ;;
    *) echo "Error: Invalid argument '$ACTION'" >&2; usage ;;
esac
