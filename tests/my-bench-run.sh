#!/bin/bash
# my-bench-run.sh --- 起動コストを実 pty で計測する
#
# issue #7（elpaca 移行の検討）の判断材料。
# 「非同期化で削減できる時間の上限 = 外部パッケージ活性化に費やしている時間」を測る。
#
# 使い方:
#   tests/my-bench-run.sh now  <試行数> <出力ディレクトリ>   # 現行設定
#   tests/my-bench-run.sh bare <試行数> <出力ディレクトリ>   # emacs -Q -nw の下限
#
# 計測はプロセス外側の wall time で行う（主用途が emacs -nw のため実 pty を使う）。

set -euo pipefail

MODE="${1:?mode (now|bare) が必要です}"
TRIALS="${2:?試行数が必要です}"
OUT_DIR="${3:?出力ディレクトリが必要です}"

PROBE_ROOT="$(CDPATH='' cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
REPO_ROOT="${BENCH_REPO_ROOT:-$PROBE_ROOT}"
EMACS="${EMACS:-emacs}"
# git -C の作業場所や隔離先のリンクから見ても、呼び出し元と同じ場所を指す。
if [[ $REPO_ROOT != /* ]]; then
  REPO_ROOT="$PWD/$REPO_ROOT"
fi
STRAIGHT_DIR="${STRAIGHT_DIR:-$REPO_ROOT/loads/straight}"
if [[ $STRAIGHT_DIR != /* ]]; then
  STRAIGHT_DIR="$PWD/$STRAIGHT_DIR"
fi
BENCH_SUBDIR="var/cache/bench/$MODE"
BENCH_ROOT="$REPO_ROOT/$BENCH_SUBDIR"

# 1 試行あたりの上限。超えたら無効試行として扱う。
TRIAL_TIMEOUT="${TRIAL_TIMEOUT:-300}"
# 1 分 loadavg がこの値を超える試行は無効にする。
LOADAVG_MAX="${LOADAVG_MAX:-4.0}"
# 無効試行の再試行上限。
RETRY_MAX="${RETRY_MAX:-8}"

# パスに使う値と試行条件は、mkdir や削除より先に検証する。
case "$MODE" in now|bare) ;; *) echo "Error: mode は now または bare です。" >&2; exit 1 ;; esac
if [ "$#" -ne 3 ] || [[ ! "$TRIALS" =~ ^[1-9][0-9]*$ ]] ||
   [[ ! "$TRIAL_TIMEOUT" =~ ^[1-9][0-9]*$ ]] ||
   [[ ! "$RETRY_MAX" =~ ^(0|[1-9][0-9]*)$ ]] ||
   [[ ! "$LOADAVG_MAX" =~ ^[0-9]+([.][0-9]+)?$ ]]; then
  echo "Error: ベンチの引数・数値設定が不正です。" >&2
  exit 1
fi
if [ -L "$REPO_ROOT/var" ] || [ -L "$REPO_ROOT/var/cache" ] || [ -L "$REPO_ROOT/var/cache/bench" ] || [ -L "$BENCH_ROOT" ]; then
  echo "Error: ベンチ専用ディレクトリの symlink は使用できません。" >&2
  exit 1
fi

for cmd in script timeout stty realpath; do
  command -v "$cmd" >/dev/null || { echo "my-bench-run: $cmd が必要です" >&2; exit 1; }
done
test "$(uname)" = Linux || { echo "my-bench-run: Linux が必要です" >&2; exit 1; }

# どちらのモードで再計測しても、作業場所の削除に manifest や生ログを巻き込まない。
bench_dir="$(realpath -m -- "${BENCH_ROOT%/*}")"
out_dir="$(realpath -m -- "$OUT_DIR")"
raw_dir="$(realpath -m -- "$OUT_DIR/raw")"
for resolved in "$out_dir" "$raw_dir"; do
  case "$resolved/" in
    "$bench_dir/bare/"*|"$bench_dir/now/"*)
      echo "Error: 計測結果の出力先は作業用の bare/ と now/ の外に指定してください。" >&2
      exit 1 ;;
  esac
done
if [[ "$raw_dir/" != "${out_dir%/}/"* ]]; then
  echo "Error: 出力先の外にある raw は集計できません。" >&2
  exit 1
fi

(umask 077; mkdir -p "$OUT_DIR/raw")

#### ベンチルートの構築（試行間で使い回す。eln-cache を温存するため永続にする） ####
setup_bench_root() {
  rm -rf "$BENCH_ROOT"
  (umask 077; mkdir -p "$BENCH_ROOT/xdg-cache")

  if [ "$MODE" = bare ]; then
    return 0
  fi

  git -C "$REPO_ROOT" checkout-index --all --prefix="$BENCH_ROOT/"
  if ! git -C "$REPO_ROOT" diff --quiet; then
    # 作業ツリー内のサブディレクトリから apply すると対象外として差分が捨てられる。
    git -C "$REPO_ROOT" diff --binary |
      git -C "$REPO_ROOT" apply --directory="$BENCH_SUBDIR" --whitespace=nowarn
  fi

  # STRAIGHT_DIR のパッケージを使う（ベンチルート配下へ再クローンしない）。
  if [ -e "$BENCH_ROOT/loads/straight" ] || [ -L "$BENCH_ROOT/loads/straight" ]; then
    find "$BENCH_ROOT/loads/straight" -depth -delete
  fi
  mkdir -p "$BENCH_ROOT/loads"
  ln -s "$STRAIGHT_DIR" "$BENCH_ROOT/loads/straight"

  # 実 early-init を退避し、統計収集を有効化する shim を被せる。
  # use-package-compute-statistics は宣言の評価より前に t でなければならないため、
  # --eval では間に合わない（--eval は init 読み込み後に処理されるため）。
  mv "$BENCH_ROOT/early-init.el" "$BENCH_ROOT/my-bench-early-init-real.el"
  cat > "$BENCH_ROOT/early-init.el" <<'MY_BENCH_EARLY_INIT'
;;; early-init.el --- ベンチ専用 shim  -*- lexical-binding: t; -*-
;; 計測実行時の一時生成物。
;; straight-base-dir はベンチルートではなく実体を指す（tests/my-test-tty-live.el と同じ理由）。
(setq my-straight-base-dir-override (getenv "MY_BENCH_STRAIGHT_BASE_DIR"))
;; 宣言ごとの経過時間を use-package に記録させる（本計測の中核）。
(setq use-package-compute-statistics t)
(load (expand-file-name "my-bench-early-init-real.el" user-emacs-directory) nil t)
MY_BENCH_EARLY_INIT

  cat > "$BENCH_ROOT/run-bench.sh" <<'MY_BENCH_RUNNER'
#!/bin/sh
set -eu
stty cols 120 rows 40
export TERM=xterm-256color
export HOME="$MY_BENCH_HOME"
export XDG_CACHE_HOME="$MY_BENCH_HOME/xdg-cache"
unset DISPLAY
exec "$MY_BENCH_EMACS" -nw --no-site-file --no-site-lisp \
  --init-directory="$MY_BENCH_HOME" \
  -L "$MY_BENCH_PROBE_ROOT/tests" \
  -l "$MY_BENCH_PROBE_ROOT/tests/my-bench-startup.el"
MY_BENCH_RUNNER
  chmod +x "$BENCH_ROOT/run-bench.sh"
}

setup_bare_runner() {
  cat > "$BENCH_ROOT/run-bench.sh" <<'MY_BARE_RUNNER'
#!/bin/sh
set -eu
stty cols 120 rows 40
export TERM=xterm-256color
export HOME="$MY_BENCH_HOME"
export XDG_CACHE_HOME="$MY_BENCH_HOME/xdg-cache"
unset DISPLAY
exec "$MY_BENCH_EMACS" -Q -nw \
  --eval '(add-hook (quote window-setup-hook) (lambda () (princ (format "MY_BENCH t1_window_setup=%.6f\n" (float-time (time-subtract (current-time) before-init-time))) (function external-debugging-output)) (kill-emacs 0)) 90)'
MY_BARE_RUNNER
  chmod +x "$BENCH_ROOT/run-bench.sh"
}

#### 1 試行 ####
# 十進数（整数または小数）であることを検査する。
# glob の case では "." 単体を通してしまうため正規表現で数字を 1 桁以上要求する。
is_decimal() {
  [[ $1 =~ ^[0-9]+([.][0-9]+)?$ ]]
}

# 成功時は経過ミリ秒を stdout へ出す。無効試行なら空を返して非ゼロ終了。
#
# この関数は if ms="$(run_trial …)" と run_trial … || true の両方、つまり条件文脈から
# 呼ばれる。条件文脈で呼ばれた関数の中では errexit が効かないため、set -e に依存せず
# すべての失敗を明示分岐する。exit は使わない（コマンド置換のサブシェルしか止まらない）。
run_trial() {
  local idx="$1"
  local log="${RUN_RAW_DIR:-$OUT_DIR/raw}/${MODE}-${idx}.log"
  local load start end verdict

  # awk の失敗を握り潰すと load が空になり、下の比較が「閾値以下」＝有効試行へ倒れる。
  if ! load="$(awk '{print $1}' /proc/loadavg)"; then
    return 1
  fi
  # 非数値のまま awk へ渡すと数値比較ではなく文字列比較になり、やはり有効試行へ倒れる。
  # 閾値側も利用者が上書きできるため同じ検査を掛ける。
  if ! is_decimal "$load" || ! is_decimal "$LOADAVG_MAX"; then
    return 1
  fi
  # 判定は awk に出力させて受ける。終了ステータスだけを見る形では
  # 「awk 自体が失敗した」と「閾値以下だった」を区別できない。
  # awk は判定文字列を出しつつ非ゼロ終了しうるので、代入自体も明示分岐する。
  if ! verdict="$(awk -v l="$load" -v m="$LOADAVG_MAX" \
      'BEGIN{ if (l > m) print "high"; else print "ok" }')"; then
    return 1
  fi
  case "$verdict" in
    high)
      # 診断ログは best-effort。書けなくても無効試行であることは変わらない。
      echo "invalid: loadavg=$load > $LOADAVG_MAX" > "$log" || true
      return 1
      ;;
    ok) ;;
    *) return 1 ;;
  esac

  if ! start="$(date +%s%N)"; then
    return 1
  fi
  if ! is_decimal "$start"; then
    return 1
  fi

  # パスは環境変数で渡し、script が評価するシェルコードへ埋め込まない。
  # shellcheck disable=SC2016
  # MY_BENCH_HOME は script が起動する子シェルで展開する。
  if ! MY_BENCH_HOME="$BENCH_ROOT" MY_BENCH_EMACS="$EMACS" \
       MY_BENCH_PROBE_ROOT="$PROBE_ROOT" MY_BENCH_STRAIGHT_BASE_DIR="$STRAIGHT_DIR/../" \
       SHELL=/bin/sh timeout "$TRIAL_TIMEOUT" \
       script -qec 'exec "$MY_BENCH_HOME/run-bench.sh"' /dev/null > "$log" 2>&1; then
    echo "invalid: nonzero-exit-or-timeout" >> "$log" || true
    return 1
  fi

  if ! end="$(date +%s%N)"; then
    return 1
  fi
  if ! is_decimal "$end"; then
    return 1
  fi
  if [ "$end" -lt "$start" ]; then
    return 1
  fi

  if ! grep -q "MY_BENCH t1_window_setup=" "$log"; then
    echo "invalid: probe-line-missing" >> "$log" || true
    return 1
  fi
  if [ "$MODE" = now ] && ! grep -q "MY_BENCH end" "$log"; then
    echo "invalid: probe-incomplete" >> "$log" || true
    return 1
  fi

  # ここから先は有効試行として扱う。計測値の根拠になるログを残せない試行は破棄する。
  if ! echo "loadavg=$load" >> "$log"; then
    return 1
  fi
  # 現状は最終コマンドの終了ステータスが関数の戻り値になるため暗黙に伝播するが、
  # 後ろへ 1 行足された瞬間に失われる。明示分岐で固定する。
  if ! printf '%s\n' "$(( (end - start) / 1000000 ))"; then
    return 1
  fi
}

#### 実行 ####
# MY_BENCH_LIB_ONLY=1 で source すると、ここまでの関数定義だけを読み込んで実行しない。
# tests/my-test-guards.sh が run_trial の fail-closed を故障注入で検査するための入口。
# 実行を止めるだけであり、いかなる検査も無効化しない。
if [ "${MY_BENCH_LIB_ONLY:-0}" = 1 ]; then
  return 0
fi

# 完走までは既存 manifest を変更しない。raw は各実行の不変データとして残す。
RUN_RAW_DIR="$(mktemp -d "$OUT_DIR/raw/$MODE-run-XXXXXX")"
manifest="$RUN_RAW_DIR/manifest.tsv"
: > "$manifest"
setup_bench_root
[ "$MODE" = bare ] && setup_bare_runner

# ウォームアップ（eln-cache とページキャッシュを温める）。値は捨てる。
echo "my-bench-run: $MODE ウォームアップ中..." >&2
for i in 1 2 3; do
  run_trial "warmup$i" >/dev/null 2>&1 || true
done

echo "my-bench-run: $MODE 本計測 ${TRIALS} 試行" >&2
: > "$RUN_RAW_DIR/wall-ms.txt"
valid=0
retries=0
i=0
while [ "$valid" -lt "$TRIALS" ]; do
  i=$((i + 1))
  if ms="$(run_trial "$i")"; then
    valid=$((valid + 1))
    echo "$ms" >> "$RUN_RAW_DIR/wall-ms.txt"
    printf '%s\t%s\n' "raw/$(basename "$RUN_RAW_DIR")/$MODE-$i.log" "$ms" >> "$manifest"
    printf '  trial %-3s %6s ms (valid %d/%d)\n' "$i" "$ms" "$valid" "$TRIALS" >&2
  else
    retries=$((retries + 1))
    printf '  trial %-3s INVALID (retry %d/%d)\n' "$i" "$retries" "$RETRY_MAX" >&2
    if [ "$retries" -gt "$RETRY_MAX" ]; then
      echo "my-bench-run: 無効試行が上限を超えました（有効 $valid/$TRIALS）。中止します。" >&2
      exit 2
    fi
  fi
done

# 全試行の完了後に manifest を置き換え、集計対象のログと経過時間を同時に確定する。
pending_manifest="$(mktemp "$OUT_DIR/.$MODE-manifest.XXXXXX")"
trap 'rm -f "$pending_manifest"' EXIT
cp "$manifest" "$pending_manifest"
mv -f "$pending_manifest" "$OUT_DIR/$MODE-manifest.tsv"
echo "my-bench-run: $MODE 完了（有効 $valid、無効 $retries）" >&2
