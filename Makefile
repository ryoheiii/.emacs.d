SHELL := /bin/bash

EMACS ?= emacs
GIT ?= git

TESTS_DIR := $(CURDIR)/tests
STRAIGHT_DIR ?= $(CURDIR)/loads/straight
STRAIGHT_REPOS ?= $(STRAIGHT_DIR)/repos
# straight のビルドディレクトリ名。elisp 側の straight-build-dir と一致させる必要が
# あるが、Make からは straight を起動せずに参照できない（prepare-straight は
# bootstrap より前に走る）ため、明示的な上書き可能変数として持つ。
# straight-use-version-specific-build-dir を有効にした場合は
# make test STRAIGHT_BUILD_NAME=build-31.1 のように上書きする。
STRAIGHT_BUILD_NAME ?= build
STRAIGHT_BUILD ?= $(STRAIGHT_DIR)/$(STRAIGHT_BUILD_NAME)
STRAIGHT_VERSIONS ?= $(STRAIGHT_DIR)/versions
TEST_STRAIGHT_DIR ?= $(STRAIGHT_DIR)
# 隔離先のリンクも Emacs も make の作業ディレクトリを基準にする。
# abspath は空白でパスを分割するため、相対パスにだけ接頭辞を付ける。
absolute_path = $(if $(filter /%,$(firstword $(1))),,$(CURDIR)/)$(1)
STRAIGHT_BASE_DIR := $(call absolute_path,$(STRAIGHT_DIR))/../
TEST_TREESIT_EXPECT ?= auto
TEST_TREESIT_DIR ?=
MY_TTY_LIVE_TEST ?= my-test-tty-live.el
MY_TTY_LIVE_TIMEOUT ?= 180
MY_TTY_LIVE_TERM ?= xterm-256color
MY_TTY_LIVE_COLUMNS ?= 120
MY_TTY_LIVE_ROWS ?= 40
MY_CPP_LIVE_PROJECT_LINES ?= 100000
MY_CPP_LIVE_TIMEOUT ?= 360
MY_LARGE_FILE_LINES ?= 5000000
MY_LARGE_FILE_MEMORY_KIB ?= 6291456
# 条件付き宣言に対応する未導入例外だけを呼び出し側で明示する。
LOCK_ALLOW_MISSING ?=

EMACS_TEST_OPTIONS = \
	--batch \
	--eval "(setq user-emacs-directory \"$$test_root/\")" \
	--eval "(setq native-comp-jit-compilation nil)" \
	--eval "(setq use-package-expand-minimally t)" \
	--eval "(setq use-package-verbose 'errors)" \
	--eval "(setq my-straight-base-dir-override \"$(STRAIGHT_BASE_DIR)\")" \
	--eval "(defvar my-test--recorded-warnings nil)" \
	--eval "(defun my-test--record-warning (type message &optional level &rest _) (push (list type message level) my-test--recorded-warnings))" \
	--eval "(advice-add 'display-warning :before 'my-test--record-warning)"

.PHONY: all prepare-straight lint lint-sh lint-el test-unit test-startup test-keybinding
.PHONY: test-cpp-config test-deferred test-invariants test-tty test-tty-live
.PHONY: test-setup test-guards test clean-test straight-thaw

all: test

# 差分を出力した後で git diff が失敗した場合もテストを開始しない。
# apply は .git を明示して親の探索を止める。TMPDIR がリポジトリ配下でも
# 複製先を起点にしないと、未ステージの変更が対象外として無視される。
define prepare_test_root
set -o pipefail; \
test_root="$$(mktemp -d)"; \
test -n "$$test_root"; \
trap 'find "$$test_root" -depth -delete' EXIT; \
$(GIT) checkout-index --all --prefix="$$test_root/"; \
diff_status=0; \
$(GIT) diff --quiet || diff_status=$$?; \
if [ "$$diff_status" -eq 1 ]; then \
	$(GIT) diff --binary | $(GIT) -C "$$test_root" --git-dir=.git apply --whitespace=nowarn; \
elif [ "$$diff_status" -ne 0 ]; then \
	exit "$$diff_status"; \
fi; \
if [[ -e "$$test_root/loads/straight" || -L "$$test_root/loads/straight" ]]; then \
	find "$$test_root/loads/straight" -depth -delete; \
fi; \
mkdir -p "$$test_root/loads"; \
ln -s "$(call absolute_path,$(TEST_STRAIGHT_DIR))" "$$test_root/loads/straight"; \
if [ -n "$(TEST_TREESIT_DIR)" ]; then \
	mkdir -p "$$test_root/var/packages/tree-sitter"; \
	cp -a "$(TEST_TREESIT_DIR)/." "$$test_root/var/packages/tree-sitter/"; \
fi;
endef

define MY_TTY_LIVE_SETUP_BODY
mv "$$test_root/early-init.el" "$$test_root/my-tty-early-init-real.el"
cat > "$$test_root/early-init.el" <<'MY_TTY_EARLY_INIT'
;;; early-init.el --- tty テスト専用 shim  -*- lexical-binding: t; -*-
;; テスト実行時の一時生成物(Emacs 31 は lexical-binding クッキー欠如を警告するため明示)
;; MY_TTY_TEST_STRAIGHT_BASE_DIR は straight-base-dir に入れる値
;; = 既存ハーネス(EMACS_TEST_OPTIONS)と同じ loads/ ディレクトリ。
;; straight は内部で straight/ を付加するため loads/straight を渡してはならない。
(setq my-straight-base-dir-override (getenv "MY_TTY_TEST_STRAIGHT_BASE_DIR"))
;; 生成物の隔離は実 early-init が担当する。
(setq native-comp-jit-compilation nil)
;; 起動時警告の構造化レコーダー(my-test-startup-check-warnings が照合する)
(defvar my-test--recorded-warnings nil)
(defun my-test--record-warning (type message &optional level &rest _)
  (push (list type message level) my-test--recorded-warnings))
(advice-add 'display-warning :before #'my-test--record-warning)
(load (expand-file-name "my-tty-early-init-real.el" user-emacs-directory) nil t)
(defvar my-test-tty-after-init-handlers nil)
(add-hook 'after-init-hook
          (lambda ()
            (setq my-test-tty-after-init-handlers
                  (find-file-name-handler "fixture.txt.gz" 'insert-file-contents))))
MY_TTY_EARLY_INIT
mkdir -p "$$test_root/xdg-cache"
printf '%s\n' 'tty gzip fixture' | gzip > "$$test_root/tty-fixture.txt.gz"
printf '%s\n' 'before' > "$$test_root/tty-persistent.txt"
cat > "$$test_root/run-tty-test.sh" <<MY_TTY_TEST_RUNNER
#!/bin/sh
set -eu
stty cols $(MY_TTY_LIVE_COLUMNS) rows $(MY_TTY_LIVE_ROWS)
export TERM=$(MY_TTY_LIVE_TERM)
export HOME="$$test_root"
export XDG_CACHE_HOME="$$test_root/xdg-cache"
export MY_TTY_TEST_STRAIGHT_BASE_DIR="$(STRAIGHT_BASE_DIR)"
exec $(EMACS) -nw --no-site-file --no-site-lisp \
  --init-directory="$$test_root" \
  "$$test_root/tty-fixture.txt.gz" \
  -L "$(TESTS_DIR)" \
  -l "$(TESTS_DIR)/my-test-startup.el" \
  -l "$(TESTS_DIR)/$(MY_TTY_LIVE_TEST)"
MY_TTY_TEST_RUNNER
chmod +x "$$test_root/run-tty-test.sh"
endef

prepare-straight:
	@set -eu; lock="$(STRAIGHT_VERSIONS)/default.el"; \
	if [ ! -e "$(STRAIGHT_REPOS)" ] && [ ! -e "$$lock" ] && [ ! -L "$$lock" ] && \
	   [ -f loads/straight/versions/default.el ]; then \
		mkdir -p "$(STRAIGHT_VERSIONS)"; \
		cp loads/straight/versions/default.el "$$lock"; \
	fi
	@mkdir -p "$(STRAIGHT_REPOS)" "$(STRAIGHT_BUILD)" "$(STRAIGHT_VERSIONS)"

# シェルスクリプトは shellcheck、Elisp は byte compile で検査する。
# 両者は依存も所要時間も独立しているためターゲットを分け、lint は集約とする。
# 分けることで、環境分離を検査する tests/my-test-guards.sh が byte compile を
# 巻き込まずに lint-sh だけを叩ける。
lint: lint-sh lint-el

# shellcheck は straight のロード環境を必要としないため、prepare_test_root を
# 経由せず作業ツリーのファイルを直接検査する。
# lint の結果を環境から切り離す。個人設定で変わると再現しなくなる。
# --norc: shellcheck は検査対象のディレクトリから上へ .shellcheckrc（およびドット
#   無しの shellcheckrc）を探し、見つからなければ $HOME のものを使う
#   （見つけた 1 つだけを使い、マージしない）。
# env -u SHELLCHECK_OPTS: この環境変数の中身はコマンドラインの前へ置かれるため、
#   --norc では防げない。SHELLCHECK_OPTS=--enable=all で optional チェックが
#   復活し、--exclude= で既定チェックを黙らせることもできる。
# この 2 つが外されていないことは make test-guards が故障注入で検査する。
lint-sh:
	@command -v shellcheck >/dev/null || { \
		printf '%s\n' "lint: shellcheck コマンドが必要です" >&2; \
		exit 1; \
	}
	@set -eu -o pipefail; \
	listing="$$($(GIT) ls-files -- '*.sh')"; \
	test -n "$$listing"; \
	mapfile -t sh_sources <<< "$$listing"; \
	env -u SHELLCHECK_OPTS shellcheck --norc -x "$${sh_sources[@]}"

# Elisp は一時ルートへ展開した early-init.el / init.el を読み込んでから、
# 作業ツリーの設定ファイルを一時ディレクトリへ byte compile する。
lint-el: | prepare-straight
	@set -eu -o pipefail; \
	$(prepare_test_root) \
	lint_dir="$$(mktemp -d)"; \
	trap 'find "$$lint_dir" -depth -delete; find "$$test_root" -depth -delete' EXIT; \
	listing="$$($(GIT) ls-files -- '*.el')"; \
	test -n "$$listing"; \
	mapfile -t sources <<< "$$listing"; \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		--eval "(setq byte-compile-dest-file-function \
			(lambda (source) \
			  (expand-file-name \
			   (concat (file-name-nondirectory source) \"c\") \
			   \"$$lint_dir/\")))" \
		-l "$(TESTS_DIR)/my-lint-el.el" \
		-f my-lint-el-run "$${sources[@]}"

test-unit: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$(TESTS_DIR)/my-test-unit.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :unit))"

# 監査で見つかったデータ保全・入力境界の回帰検査。
.PHONY: test-audit test-audit-shell
test-audit: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-audit.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :audit))"

test-audit-shell:
	@python3 tests/my-test-audit-shell.py
	@python3 tests/my-test-single-live-driver.py

test-startup: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el"

test-keybinding: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el" \
		-l "$(TESTS_DIR)/my-test-keybindings.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :keybinding))"

test-deferred: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el" \
		-l "$(TESTS_DIR)/my-test-deferred.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :deferred))"

# 大容量バッファと多数バッファで実補完候補を検査する。
.PHONY: test-completion-stress test-cpp-live test-large-file-live
test-completion-stress: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el" \
		-l "$(TESTS_DIR)/my-test-completion-stress.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :completion-stress))"

# 通常の tty と同じ隔離起動を使い、大規模 C 編集を二度の起動で検証する。
test-cpp-live: export TEST_TREESIT_EXPECT := $(TEST_TREESIT_EXPECT)
test-cpp-live:
	+@MY_CPP_LIVE_PROJECT_LINES="$(MY_CPP_LIVE_PROJECT_LINES)" $(MAKE) test-tty-live \
		MY_TTY_LIVE_TEST=my-test-cpp-live.el MY_TTY_LIVE_TIMEOUT=$(MY_CPP_LIVE_TIMEOUT)

# 巨大な単一ソースは通常の全検査へ含めず、明示した規模で個別に実行する。
test-large-file-live:
	+@set -eu; ulimit -v "$(MY_LARGE_FILE_MEMORY_KIB)"; \
	MY_LARGE_FILE_LINES="$(MY_LARGE_FILE_LINES)" $(MAKE) test-tty-live \
		MY_TTY_LIVE_TEST=my-test-large-file-live.el MY_TTY_LIVE_TIMEOUT=900

test-invariants: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el" \
		-l "$(TESTS_DIR)/my-test-global-modes.el" \
		-l "$(TESTS_DIR)/my-test-packages.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :invariant))"

test-tty: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el" \
		-l "$(TESTS_DIR)/my-test-tty.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :tty))"

test-tty-live: export MY_TTY_LIVE_SETUP = $(MY_TTY_LIVE_SETUP_BODY)
test-tty-live: | prepare-straight
	@set -eu; \
	test "$$(uname)" = Linux || { \
		printf '%s\n' "test-tty-live: Linux が必要です" >&2; \
		exit 1; \
	}; \
	command -v script >/dev/null || { \
		printf '%s\n' "test-tty-live: script コマンドが必要です" >&2; \
		exit 1; \
	}; \
	command -v timeout >/dev/null || { \
		printf '%s\n' "test-tty-live: timeout コマンドが必要です" >&2; \
		exit 1; \
	}; \
	$(prepare_test_root) \
	export test_root; \
	$(SHELL) -eu -c "$$MY_TTY_LIVE_SETUP"; \
	sh -n "$$test_root/run-tty-test.sh"; \
	for phase in write read; do \
		MY_TTY_TEST_PHASE="$$phase" SHELL=/bin/sh timeout $(MY_TTY_LIVE_TIMEOUT) \
			script -qec 'exec "$$test_root/run-tty-test.sh"' /dev/null; \
		if [ ! -f "$$test_root/tty-complete-$$phase" ]; then \
			printf 'tty-live 未完走: %s\n' "$$phase" >&2; \
			exit 1; \
		fi; \
	done

# GUI も tty-live と同じ early-init ラッパーで保存先を隔離し、STRAIGHT_DIR の依存を使う。
.PHONY: test-platform test-gui
test-platform: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" -l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el" -l "$(TESTS_DIR)/my-test-platform.el" \
		--eval "(ert-run-tests-batch-and-exit '(tag :platform))"

# Xvfb では外部 IM のデーモンを前提にしない。GTK の診断は display-warning を通らない。
test-gui: export MY_TTY_LIVE_SETUP = $(MY_TTY_LIVE_SETUP_BODY)
test-gui: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	export test_root; \
	$(SHELL) -eu -c "$$MY_TTY_LIVE_SETUP"; \
	status=0; \
	HOME="$$test_root" XDG_CACHE_HOME="$$test_root/xdg-cache" \
	GTK_IM_MODULE="$${GTK_IM_MODULE:-gtk-im-context-simple}" \
	MY_TTY_TEST_STRAIGHT_BASE_DIR="$(STRAIGHT_BASE_DIR)" \
	timeout 180 $(EMACS) --no-site-file --no-site-lisp --init-directory="$$test_root" \
		-L "$(TESTS_DIR)" -l "$(TESTS_DIR)/my-test-gui.el" 2>"$$test_root/gui-stderr.log" || status=$$?; \
	cat "$$test_root/gui-stderr.log" >&2; \
	cat "$$test_root/gui-results.log"; \
	if [ "$$status" -ne 0 ]; then exit "$$status"; fi; \
	awk '/(WARNING|CRITICAL|ERROR) [*][*]|^(Warning|Error|Emergency) \(/ { exit 1 }' "$$test_root/gui-stderr.log"

test-cpp-config: export TEST_TREESIT_EXPECT := $(TEST_TREESIT_EXPECT)
test-cpp-config: | prepare-straight
	@set -eu; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-L "$(TESTS_DIR)" \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		-l "$(TESTS_DIR)/my-test-startup.el" \
		-l "$(TESTS_DIR)/my-test-cpp-config.el" \
		-l "$(TESTS_DIR)/my-test-cpp-lane.el" \
		-f my-test-cpp-lane-run

test-setup:
	@set -eu; \
	test_home="$$(mktemp -d)"; \
	test -n "$$test_home"; \
	trap 'find "$$test_home" -depth -delete' EXIT; \
	EMACS_SETUP_TEST_SANDBOX=1 HOME="$$test_home" ./test-emacs-setup.sh

# テスト基盤と lint 基盤が、失敗を成功と誤判定しないことを故障注入で検査する。
# 子として test-emacs-setup.sh を何度も起動するため、test-setup と同じ隔離 HOME を渡す。
test-guards:
	@set -eu; \
	test_home="$$(mktemp -d)"; \
	test -n "$$test_home"; \
	trap 'find "$$test_home" -depth -delete' EXIT; \
	EMACS_SETUP_TEST_SANDBOX=1 HOME="$$test_home" MAKE="$(MAKE)" ./tests/my-test-guards.sh

test:
	+@$(MAKE) lint
	+@$(MAKE) test-unit
	+@$(MAKE) test-startup
	+@$(MAKE) test-keybinding
	+@$(MAKE) test-cpp-config
	+@$(MAKE) test-deferred
	+@$(MAKE) test-completion-stress
	+@$(MAKE) test-invariants
	+@$(MAKE) test-tty
	+@$(MAKE) test-tty-live
	+@$(MAKE) test-cpp-live
	+@$(MAKE) test-setup
	+@$(MAKE) test-guards
	+@$(MAKE) test-audit
	+@$(MAKE) test-audit-shell
	+@$(MAKE) test-platform

# CI のキャッシュを lockfile のリビジョンへ揃える。
# thaw 中の対話プロンプト（例: straight.el 自身のブランチ正規化確認）は
# batch では表示できず error になるため、「c: この repo の処理をキャンセルして
# 先へ進む」を自動応答する。スキップ内容はログの message で確認できる。
# thaw 後に straight-check-all を続ける理由: straight-vc-git-check-out-commit は
# チェックアウト成功時 (cl-return) に straight-register-repo-modification を通らず、
# 変更が記録されない。early-init.el で find-at-startup を外しているため、
# リビジョン変更時に古い .elc とチェックアウト後のソースが食い違う。
# straight-check-all は find-when-checking 経路 (only-once に影響されない) で
# 変更を検出して必要な分だけリビルドする。
straight-thaw: | prepare-straight
	@set -eu; \
	test "$${CI:-}" = "true"; \
	test ! -L "$(STRAIGHT_REPOS)"; \
	test ! -L "$(STRAIGHT_BUILD)"; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		-l "$$test_root/early-init.el" \
		-l "$$test_root/init.el" \
		--eval "(advice-add 'straight--popup-raw :override \
			(lambda (prompt actions) \
			  (message \"thaw prompt を自動キャンセル: %s\" prompt) \
			  (funcall (nth 2 (assoc \"c\" actions)))))" \
		-f straight-thaw-versions \
		-f straight-check-all
	+@$(MAKE) check-lockfile

.PHONY: check-lockfile install-test-grammars
check-lockfile:
	@python3 tests/my-check-lockfile.py loads/straight/versions/default.el "$(STRAIGHT_REPOS)" $(foreach repo,$(LOCK_ALLOW_MISSING),--allow-missing $(repo))

# 導入先は必須。固定タグの取得元は my-treesit.el のみで管理する。
install-test-grammars:
	@set -eu; \
	test -n "$(TEST_TREESIT_DIR)"; \
	mkdir -p "$(TEST_TREESIT_DIR)"; \
	$(prepare_test_root) \
	$(EMACS) $(EMACS_TEST_OPTIONS) \
		--eval '(setq my/treesit-setup-only t)' \
		-l "$$test_root/early-init.el" \
		--eval "(setq my/treesit-grammar-dir (expand-file-name \"$(TEST_TREESIT_DIR)/\"))" \
		-l "$$test_root/loads/site-elisp/my-treesit.el" \
		-f my/treesit-install-c-grammars

clean-test:
	@find "$(TESTS_DIR)" -type f -name '*.elc' -delete
