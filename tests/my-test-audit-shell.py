#!/usr/bin/env python3
"""監査で再現した破損・誤成功を、使い捨て HOME とスタブで検査する。"""
import os
from pathlib import Path
import platform
import runpy
import contextlib
import io
import json
import re
from unittest import mock
import shutil
import subprocess
import tarfile
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


class AuditShellTests(unittest.TestCase):
    def run_lsp_reproducer(self, body, output_root=None, repo=ROOT):
        """実ランナーの終端判定へ、成功・欠落・非同期失敗の出力を注入する。"""
        self.stub('emacs', body)
        for command in ('clang', 'clangd'):
            self.stub(command, 'exit 0\n')
        straight = self.root / 'straight'
        bootstrap = straight / 'repos/straight.el/bootstrap.el'
        bootstrap.parent.mkdir(parents=True)
        bootstrap.write_text('')
        return self.run_cmd(
            'python3', str(ROOT / 'tests/performance/run-lsp-live.py'),
            '--repo', str(repo), '--straight', str(straight),
            '--emacs', str(self.bin / 'emacs'),
            '--output-root', str(output_root or self.root / 'lsp-result'), '--lines', '100000')

    def unstaged_config(self):
        """インデックスと作業ツリーで異なる起動設定を用意する。"""
        config = self.repo / 'early-init.el'
        config.write_text(';;; staged\n')
        (self.repo / 'loads').mkdir()
        (self.repo / 'loads/init.el').touch()
        self.assertEqual(self.run_cmd('git', 'init', '-q', str(self.repo)).returncode, 0)
        self.assertEqual(self.run_cmd('git', 'add', '.', cwd=self.repo).returncode, 0)
        config.write_text(';;; unstaged\n')
        return config

    def test_make_applies_changes_with_tmpdir_inside_worktree(self):
        config = self.unstaged_config()
        tmpdir = self.root / 'tmp link'
        tmpdir.symlink_to(self.repo)
        self.env['TMPDIR'] = str(tmpdir)
        self.stub('emacs', 'for arg; do case "$arg" in */early-init.el) exec cat "$arg";; esac; done\nexit 1\n')
        result = self.run_cmd('make', '--no-print-directory', '-f', str(ROOT / 'Makefile'),
                              'test-startup', 'EMACS=emacs', f'STRAIGHT_DIR={self.root}/straight',
                              cwd=self.repo)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, config.read_text())

    def test_gui_input_method_and_native_warnings(self):
        """外部 IM がない GUI でも動作し、Emacs の外で出る警告も失敗とする。"""
        self.unstaged_config()
        self.stub('emacs', 'echo "${GTK_IM_MODULE:-}" > "$HOME/gui-results.log"\n'
                  'if [ -n "$DIAGNOSTIC" ]; then echo "$DIAGNOSTIC" >&2; fi\n')
        cmd = ('make', '--no-print-directory', '-f', str(ROOT / 'Makefile'),
               'test-gui', 'EMACS=emacs', f'STRAIGHT_DIR={self.root}/straight')
        self.env.pop('GTK_IM_MODULE', None)
        self.env['DIAGNOSTIC'] = ''
        result = self.run_cmd(*cmd, cwd=self.repo)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), 'gtk-im-context-simple')
        self.env['GTK_IM_MODULE'] = 'xim'
        result = self.run_cmd(*cmd, cwd=self.repo)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.strip(), 'xim')
        for diagnostic in ('GLib-GIO-CRITICAL **: test', 'Gtk-WARNING **: test'):
            self.env['DIAGNOSTIC'] = diagnostic
            result = self.run_cmd(*cmd, cwd=self.repo)
            self.assertNotEqual(result.returncode, 0)
            self.assertIn(diagnostic, result.stderr)

    def test_prepare_straight_seeds_only_new_cache(self):
        """空の検証先も配布版を使い、作成済みの lockfile は上書きしない。"""
        target = self.root / 'straight'
        lock = Path('versions/default.el')
        cmd = ('make', 'prepare-straight', f'STRAIGHT_DIR={target}')
        self.assertEqual(self.run_cmd(*cmd, cwd=ROOT).returncode, 0)
        self.assertEqual((target / lock).read_bytes(), (ROOT / 'loads/straight' / lock).read_bytes())
        (target / lock).write_text('keep')
        self.assertEqual(self.run_cmd(*cmd, cwd=ROOT).returncode, 0)
        self.assertEqual((target / lock).read_text(), 'keep')

    def test_make_straight_paths_are_relative_to_checkout(self):
        """隔離先からも、空白やリンクを含む指定先を参照できる。"""
        self.unstaged_config()
        cache = self.repo / 'cache dir/straight'
        cache.mkdir(parents=True)
        override = self.repo / 'other cache'
        (self.root / 'shared').mkdir()
        override.symlink_to(self.root / 'shared')
        self.stub('emacs', 'printf "%s\\n" "$@"\n'
                  'for arg; do case "$arg" in */early-init.el)\n'
                  '  [ "${arg%/*}/loads/straight" -ef "$EXPECTED" ]; exit $?;;\n'
                  'esac; done\nexit 1\n')
        for path, options, expected in (('cache dir/straight', [], cache),
                                        (str(cache), ['TEST_STRAIGHT_DIR=other cache'], override)):
            with self.subTest(path=path):
                self.env['EXPECTED'] = str(expected)
                result = self.run_cmd('make', '--no-print-directory', '-f', str(ROOT / 'Makefile'),
                                      'test-startup', 'EMACS=emacs', f'STRAIGHT_DIR={path}', *options,
                                      cwd=self.repo)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn(f'my-straight-base-dir-override "{cache}/../"', result.stdout)

    def test_lsp_reproducer_applies_changes_inside_another_repo(self):
        config = self.unstaged_config()
        outer = self.root / 'output repo'
        self.assertEqual(self.run_cmd('git', 'init', '-q', str(outer)).returncode, 0)
        output = outer / 'result'
        result = self.run_lsp_reproducer("echo 'LSP_LIVE success nil cpu=1.0'\n",
                                         output_root=output, repo=self.repo)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((output / 'init/early-real.el').read_text(), config.read_text())

    def test_lsp_reproducer_rejects_worktree_output(self):
        self.unstaged_config()
        output = self.repo / 'generated-result'
        result = self.run_lsp_reproducer('exit 0\n', output_root=output, repo=self.repo)
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn('作業ツリー外', result.stderr)
        self.assertFalse(output.exists())

    def test_lsp_reproducer_requires_completion_marker(self):
        result = self.run_lsp_reproducer('exit 0\n')
        self.assertNotEqual(result.returncode, 0, '操作未完了の exit 0 を成功にした')

    def test_lsp_reproducer_rejects_async_error_after_success(self):
        result = self.run_lsp_reproducer(
            "printf '%s\\n' 'LSP_LIVE success nil cpu=1.0' "
            "'Error running timer: fixture failure'\n")
        self.assertNotEqual(result.returncode, 0, '非同期エラーを成功にした')

    def test_lsp_reproducer_rejects_warning_after_success(self):
        result = self.run_lsp_reproducer(
            "printf '%s\\n' 'LSP_LIVE success nil cpu=1.0' "
            "'Warning (fixture): shutdown warning'\n")
        self.assertNotEqual(result.returncode, 0, '終了時の警告を成功にした')
        metrics = json.loads((self.root / 'lsp-result/metrics.json').read_text())
        self.assertEqual(metrics['process_exit_code'], 0)
        self.assertEqual(metrics['warnings'], ['Warning (fixture): shutdown warning'])

    def test_lsp_reproducer_accepts_completed_operations(self):
        result = self.run_lsp_reproducer(
            "printf '%s\\n' 'LSP_LIVE success nil cpu=1.0'\n")
        self.assertEqual(result.returncode, 0, result.stderr)

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix='emacs-audit-test-')
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.home = self.root / 'home'
        self.repo = self.home / '.emacs.d'
        self.repo.mkdir(parents=True)
        self.bin = self.root / 'bin'
        self.bin.mkdir()
        self.env = dict(os.environ, HOME=str(self.home), PATH=f'{self.bin}:{os.defpath}',
                        EMACS_SETUP_TEST_SANDBOX='1')
        # 新たな処理経路が増えても実サービスやホストを変更させない。
        for name in ('sudo', 'curl', 'fnm', 'node', 'npm', 'codex'):
            self.stub(name, 'exit 97\n')
        self.stub('emacs', 'if [ -n "${EMACS_SETUP_BUILD_COMPLETE:-}" ]; then\n'
                  '  printf ok > "$EMACS_SETUP_BUILD_COMPLETE"\nfi\n')

    def stub(self, name, body):
        p = self.bin / name
        p.write_text('#!/bin/bash\n' + body)
        p.chmod(0o755)

    def run_cmd(self, *args, cwd=None):
        return subprocess.run(args, env=self.env, cwd=cwd or ROOT,
                              text=True, capture_output=True, timeout=30)

    def setup_cmd(self, *args):
        return self.run_cmd('bash', str(ROOT / 'emacs-setup.sh'), *args)

    def fail_after_move(self, destination, mode):
        """対象の rename 後に一度だけ失敗または親シェルへのシグナルを注入する。"""
        marker = self.root / 'move-fault-fired'
        marker.unlink(missing_ok=True)
        self.env.update(FAIL_DEST=str(destination), FAIL_MODE=mode, FAIL_MARKER=str(marker))
        self.stub('mv', 'if [ "${!#}" = "$FAIL_DEST" ] && [ ! -e "$FAIL_MARKER" ]; then\n'
                  '  /bin/mv "$@" || exit $?\n'
                  '  : > "$FAIL_MARKER"\n'
                  '  if [ "$FAIL_MODE" = error ]; then exit 9; fi\n'
                  '  kill -s "$FAIL_MODE" "$PPID"\n'
                  '  exit 0\n'
                  'fi\nexec /bin/mv "$@"\n')
        return marker

    def package_tree(self):
        s = self.repo / 'loads/straight'
        (s / 'repos/straight.el').mkdir(parents=True)
        (s / 'repos/straight.el/bootstrap.el').write_text(";;; -*- lexical-binding: t; -*-\n(provide 'straight)\n")
        (s / 'repos/example').mkdir(parents=True)
        (s / 'repos/example/data').write_text('old package')
        (s / 'versions').mkdir()
        (s / 'versions/default.el').write_text('(("example" . "abc"))')
        return s

    def node_archive(self, node='echo v22.0.0\n', npm='echo 10.0.0\n'):
        arch = {'x86_64': 'x64', 'aarch64': 'arm64', 'armv7l': 'armv7l'}[platform.machine()]
        name = f'node-v22.0.0-linux-{arch}'
        src = self.root / 'node-src'
        if src.exists():
            shutil.rmtree(src)
        (src / 'bin').mkdir(parents=True)
        for command, body in (('node', node), ('npm', npm)):
            if body is not None:
                p = src / 'bin' / command
                p.write_text('#!/bin/bash\n' + body)
                p.chmod(0o755)
        dl = self.home / '.local/downloads/node'
        dl.mkdir(parents=True, exist_ok=True)
        with tarfile.open(dl / (name + '.tar.xz'), 'w:xz') as t:
            t.add(src, arcname=name)
        return self.home / '.local/share/nodejs' / name

    def test_surplus_arguments_do_not_modify_home(self):
        marker = self.repo / 'var/backup/precious'
        marker.parent.mkdir(parents=True)
        marker.write_text('unrecoverable')
        for action in ('--clean', '--clean-cache', '--clean-all', '--uninstall', '--uninstall-node',
                       '--setup-node', '--setup-treesit', '--list', '--packing-package',
                       '--extract-package', '--help'):
            with self.subTest(action=action):
                r = self.setup_cmd(action, '--help')
                self.assertNotEqual(r.returncode, 0, r.stdout)
                self.assertEqual(marker.read_text(), 'unrecoverable')

    def test_empty_gui_option_is_rejected_before_setup_or_download(self):
        """空の GUI 指定を既定値に置き換えて導入を始めない。"""
        invoked = self.home / 'invoked'
        for command in ('sudo', 'wget'):
            self.stub(command, ': > "$HOME/invoked"\nexit 97\n')
        for action in (('--setup',), ('--install', '31.1')):
            for option in ('--gui', '-g'):
                with self.subTest(action=action, option=option):
                    invoked.unlink(missing_ok=True)
                    result = self.setup_cmd(*action, option, '')
                    self.assertFalse(invoked.exists())
                    self.assertEqual(result.returncode, 1)
                    self.assertIn('requires a value', result.stderr)

    def test_emacs_install_and_uninstall_reject_linked_source(self):
        """ソースのリンク先で make を実行せず、既存のツールも削除しない。"""
        source = self.home / '.local/downloads/emacs'
        source.parent.mkdir(parents=True)
        target = self.root / 'other-project'
        source.symlink_to(target)
        tool = self.home / '.local/bin/ctags'
        tool.parent.mkdir()
        tool.write_text('keep')
        invoked = self.home / 'invoked'
        for command in ('wget', 'make'):
            self.stub(command, ': > "$HOME/invoked"\nexit 97\n')
        for existing in (False, True):
            if existing:
                target.mkdir()
            for action in (('--install', '31.1'), ('--uninstall',)):
                with self.subTest(existing=existing, action=action):
                    invoked.unlink(missing_ok=True)
                    result = self.setup_cmd(*action)
                    self.assertFalse(invoked.exists())
                    self.assertTrue(source.is_symlink())
                    self.assertEqual(tool.read_text(), 'keep')
                    self.assertNotEqual(result.returncode, 0)
                    self.assertIn('symlink', result.stderr)

    def test_uninstall_preserves_unconfigured_source_and_existing_tools(self):
        """同名のダウンロード先だけで Emacs の導入済みツリーと判定しない。"""
        other = self.root / 'other.mk'
        other.write_text('uninstall:\n\t@exit 0\n')
        for state in ('missing', 'empty', 'linked', 'linked-marker', 'unrelated'):
            with self.subTest(state=state):
                home = self.home / state
                self.env['HOME'] = str(home)
                source = home / '.local/downloads/emacs'
                tool = home / '.local/bin/ctags'
                tool.parent.mkdir(parents=True)
                (source / 'src').mkdir(parents=True)
                (source / 'notes').write_text('keep')
                tool.write_text('keep')
                makefile = source / 'Makefile'
                if state == 'unrelated':
                    makefile.write_text('all:\n\t@exit 0\n')
                else:
                    (source / 'src/emacs.c').write_text('/* fixture */\n')
                if state == 'empty':
                    makefile.touch()
                elif state == 'linked':
                    makefile.symlink_to(other)
                elif state == 'linked-marker':
                    # ビルド済みでも未導入の印を信用できなければ、どちらの削除も行わない。
                    makefile.write_text(other.read_text())
                    (source / '.build-only').symlink_to(other)
                result = self.setup_cmd('--uninstall')
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual((source / 'notes').read_text(), 'keep')
                self.assertEqual(tool.read_text(), 'keep')

    def test_clean_cache_preserves_state_and_installed_tools(self):
        for part in ('state', 'backup', 'packages', 'cache', 'tmp'):
            marker = self.repo / 'var' / part / 'sentinel'
            marker.parent.mkdir(parents=True)
            marker.write_text(part)
        # キャッシュ内のリンクを削除しても、参照先には触れない。
        (self.repo / 'var/cache/state-link').symlink_to('../state')
        result = self.setup_cmd('--clean-cache')
        self.assertEqual(result.returncode, 0, result.stderr)
        for part in ('state', 'backup', 'packages'):
            self.assertEqual((self.repo / 'var' / part / 'sentinel').read_text(), part)
        for part in ('cache', 'tmp'):
            self.assertFalse((self.repo / 'var' / part).exists())
        self.assertEqual(self.setup_cmd('--clean-cache').returncode, 0)

    def test_clean_cache_preserves_linked_directories(self):
        external = self.root / 'external'
        external.mkdir()
        (external / 'sentinel').write_text('keep')
        for part in ('var', 'var/cache', 'var/tmp'):
            with self.subTest(part=part):
                link = self.repo / part
                link.parent.mkdir(parents=True, exist_ok=True)
                link.symlink_to(external)
                self.assertEqual(self.setup_cmd('--clean-cache').returncode, 0)
                self.assertTrue(link.is_symlink())
                self.assertEqual((external / 'sentinel').read_text(), 'keep')
                link.unlink()

    def test_linked_loads_allows_packing_but_not_replacement_or_deletion(self):
        """loads が共有先へのリンクなら、削除・復元を始める前に止める。"""
        loads = self.package_tree().parent
        shared = self.root / 'shared'
        loads.rename(shared)
        loads.symlink_to(shared)
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        history = self.repo / 'var/state/history'
        history.parent.mkdir(parents=True)
        history.write_text('keep')
        marker = shared / 'straight/local'
        for action in ('--extract-package', '--clean-all'):
            with self.subTest(action=action):
                marker.write_text('keep')
                self.assertNotEqual(self.setup_cmd(action).returncode, 0)
                self.assertTrue(loads.is_symlink())
                self.assertEqual(marker.read_text(), 'keep')
                self.assertEqual(history.read_text(), 'keep')

    def test_failed_archive_preserves_previous_archive(self):
        self.package_tree()
        archive = self.repo / 'package.tar.gz'
        archive.write_bytes(b'precious archive')
        self.stub('tar', 'while [ "$#" -gt 0 ]; do\n'
                  'if [ "$1" = -czf ]; then shift; echo broken > "$1"; exit 9; fi\n'
                  'shift\ndone\nexit 9\n')
        r = self.setup_cmd('--packing-package')
        self.assertNotEqual(r.returncode, 0)
        self.assertEqual(archive.read_bytes(), b'precious archive')
        self.assertEqual(sorted(p.name for p in self.repo.iterdir()), ['loads', 'package.tar.gz'])

    def test_package_layout_checked_before_replacement(self):
        """必須項目が不完全なら正常なアーカイブや復元先を上書きしない。"""
        original = self.package_tree()
        for member, kind in (('repos', 'link'), ('versions/default.el', 'link'),
                             ('repos', 'file'), ('versions/default.el', 'dir'),
                             ('repos', 'dir'), ('versions/default.el', 'empty'),
                             ('repos/straight.el', 'link'), ('repos/straight.el/bootstrap.el', 'empty'),
                             ('versions', 'link'), ('.', 'link')):
            with self.subTest(member=member, kind=kind), tempfile.TemporaryDirectory() as home:
                self.env['HOME'] = home
                repo = Path(home) / '.emacs.d'
                archive = repo / 'package.tar.gz'
                tree = shutil.copytree(original, repo / 'loads/straight')
                path = tree / member
                saved = Path(home) / 'saved'
                path.rename(saved)
                if kind == 'link':
                    path.symlink_to(original / member)
                elif kind == 'file':
                    path.write_text('invalid')
                elif kind == 'empty':
                    path.touch()
                else:
                    path.mkdir()

                # 作成元では tar に渡すパスの親ディレクトリだけリンクでもよい。
                if member not in ('.', 'versions'):
                    archive.write_bytes(b'previous archive')
                    packed = self.setup_cmd('--packing-package')
                    self.assertNotEqual(packed.returncode, 0)
                    self.assertEqual(archive.read_bytes(), b'previous archive')

                # 不正な構造を直接収録し、復元先には正常なツリーを戻しておく。
                with tarfile.open(archive, 'w:gz') as tar:
                    tar.add(tree, arcname='straight')
                path.rename(Path(home) / 'invalid')
                saved.rename(path)
                (tree / 'local').write_text('keep')
                result = self.setup_cmd('--extract-package')
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual((tree / 'local').read_text(), 'keep')
                self.assertFalse(tree.with_suffix('.bak').exists())
                self.assertFalse(list(tree.parent.glob('.extract-*')))
                self.assertEqual((original / 'repos/example/data').read_text(), 'old package')

    def test_package_roundtrip_keeps_internal_link(self):
        """作成元の親がリンクでも実体を収録し、パッケージ内の相対リンクは残す。"""
        tree = self.package_tree()
        versions = tree / 'versions'
        versions.rename(self.root / 'versions')
        versions.symlink_to(self.root / 'versions')
        link = tree / 'repos/example/link'
        link.symlink_to('data')
        # 個人の tar 設定でリンクを実体にしたり、作成・展開時にデータを欠落させない。
        self.env['TAR_OPTIONS'] = '--dereference --exclude=data'
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        link.unlink()
        self.env['TAR_OPTIONS'] = '--exclude=data'
        self.assertEqual(self.setup_cmd('--extract-package').returncode, 0)
        self.assertFalse(versions.is_symlink())
        self.assertTrue((versions / 'default.el').is_file())
        self.assertEqual(os.readlink(link), 'data')
        self.assertEqual(link.read_text(), 'old package')

    def test_extract_preserves_grammars_and_server(self):
        self.package_tree()
        for part in ('tree-sitter', 'copilot', 'eln-cache'):
            base = 'var/cache' if part == 'eln-cache' else 'var/packages'
            p = self.repo / base / part / 'sentinel'
            p.parent.mkdir(parents=True)
            p.write_text(part)
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        r = self.setup_cmd('--extract-package')
        self.assertEqual(r.returncode, 0, r.stderr)
        for part in ('tree-sitter', 'copilot'):
            self.assertEqual((self.repo / 'var/packages' / part / 'sentinel').read_text(), part)
        self.assertFalse((self.repo / 'var/cache/eln-cache').exists())

    def early_init_fixture(self):
        """隔離した実 Emacs で early-init.el を読み、外部からの取得を禁止する。"""
        emacs = shutil.which('emacs')
        if emacs is None:
            self.skipTest('起動判定の検査には Emacs が必要です。')
        self.env['AUDIT_REAL_EMACS'] = emacs
        self.stub('emacs', 'exec "$AUDIT_REAL_EMACS" -Q '
                  '--eval "(setq native-comp-jit-compilation nil)" '
                  '--eval "(defun url-retrieve-synchronously (&rest _) (kill-emacs 97))" "$@"\n')
        shutil.copyfile(ROOT / 'early-init.el', self.repo / 'early-init.el')
        site = self.repo / 'loads/site-elisp'
        site.mkdir(parents=True)
        shutil.copyfile(ROOT / 'loads/site-elisp/my-runtime.el', site / 'my-runtime.el')
        return site

    def test_treesit_setup_without_straight(self):
        """straight の導入前も、保存先の初期化を済ませて文法導入へ進む。"""
        site = self.early_init_fixture()
        (site / 'my-treesit.el').write_text(
            ';;; -*- lexical-binding: t; -*-\n'
            '(defun my/treesit-install-c-grammars ()\n'
            '  (with-temp-file (my-set-package "grammar-ran") (insert "done")))\n')
        result = self.setup_cmd('--setup-treesit')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.repo / 'var/packages/grammar-ran').read_text(), 'done')
        self.assertFalse((self.repo / 'loads/straight').exists())

    def package_build_fixture(self, error_log=''):
        """実 Emacs で起動判定を評価し、依存のビルドは fixture 内へ隔離する。"""
        self.early_init_fixture()
        tree = self.package_tree()
        # init-loader の捕捉後の状態を再現する。診断本文は外へ出してはいけない。
        self.env['AUDIT_INIT_ERROR_LOG'] = error_log or ''
        init = '' if error_log is None else (
            '(defun init-loader-error-log () (getenv "AUDIT_INIT_ERROR_LOG"))\n')
        init += ('(defun straight-rebuild-all ()\n'
                 '  (with-temp-file (expand-file-name "rebuild-ran" user-emacs-directory)\n'
                 '    (insert "rebuilt")))\n')
        (self.repo / 'init.el').write_text(';;; -*- lexical-binding: t; -*-\n' + init)
        (tree / 'repos/example/data').write_text('restored package')
        packed = self.setup_cmd('--packing-package')
        self.assertEqual(packed.returncode, 0, packed.stderr)
        (tree / 'repos/example/data').write_text('original package')
        return tree

    def test_extract_builds_after_clean_startup(self):
        tree = self.package_build_fixture()
        result = self.setup_cmd('--extract-package')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue((self.repo / 'rebuild-ran').exists())
        self.assertEqual((tree / 'repos/example/data').read_text(), 'restored package')
        self.assertFalse(tree.with_suffix('.bak').exists())

    def assert_incomplete_build(self, tree):
        result = self.setup_cmd('--extract-package')
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse((self.repo / 'rebuild-ran').exists())
        self.assertEqual((tree.with_suffix('.bak') / 'repos/example/data').read_text(),
                         'original package')
        self.assertEqual((tree / 'repos/example/data').read_text(), 'restored package')
        self.assertFalse(list(tree.parent.glob('.extract-*')))
        return result

    def test_extract_keeps_backup_on_early_zero_exit(self):
        """リビルド中に実 Emacs が正常終了しても旧ツリーを消さない。"""
        tree = self.package_build_fixture()
        with (self.repo / 'init.el').open('a') as init:
            init.write('(defun straight-rebuild-all () (kill-emacs 0))\n')
        self.assert_incomplete_build(tree)

    def test_extract_accepts_quoted_home_and_removes_staging(self):
        """HOME の引用符をシェルや Elisp のコードへ混ぜない。"""
        for name in ("home's directory", 'home "quoted" directory', "日本語 引用'あり"):
            with self.subTest(name=name):
                self.home = self.root / name
                self.repo = self.home / '.emacs.d'
                self.repo.mkdir(parents=True)
                self.env['HOME'] = str(self.home)
                self.env['LC_ALL'] = 'C'
                tree = self.package_build_fixture()
                result = self.setup_cmd('--extract-package')
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertTrue((self.repo / 'rebuild-ran').exists())
                self.assertFalse(tree.with_suffix('.bak').exists())
                self.assertEqual(list((self.repo / 'loads').glob('.extract-*')), [])

    def test_extract_keeps_backup_when_startup_errors_are_captured(self):
        diagnostic = 'fixture-private-error-details'
        tree = self.package_build_fixture(diagnostic)
        result = self.assert_incomplete_build(tree)
        self.assertNotIn(diagnostic, result.stdout + result.stderr)

    def test_extract_recovery_commands_accept_quoted_home(self):
        """C ロケール・日本語・引用符の HOME でも失敗時の案内から復旧できる。"""
        for name in ("home's directory", 'home "quoted" directory', "日本語 引用'あり"):
            with self.subTest(name=name):
                self.home = self.root / name
                self.repo = self.home / '.emacs.d'
                self.repo.mkdir(parents=True)
                self.env['HOME'] = str(self.home)
                self.env['LC_ALL'] = 'C'
                tree = self.package_build_fixture('fixture-startup-error')
                result = self.setup_cmd('--extract-package')
                self.assertNotEqual(result.returncode, 0)
                commands = [line.strip() for line in result.stderr.splitlines()
                            if line.strip().startswith(('rm -rf ', 'mv '))]
                self.assertEqual(len(commands), 2, result.stderr)
                script = '\n'.join(commands)
                if name.startswith('日本語'):
                    self.assertTrue(script.isascii(), script)
                    self.assertIn("$'", script)
                syntax = self.run_cmd('bash', '-n', '-c', script)
                self.assertEqual(syntax.returncode, 0, syntax.stderr)
                # 表示したコマンドを実行する前に、対象が fixture 内だけか確認する。
                # C locale の %q が出す $'\\NNN' も Bash 本体で解釈する。
                # 復旧処理を行わない関数へ差し替え、まず引数だけを照合する。
                inspected = self.run_cmd(
                    'bash', '-eu', '-c',
                    "rm() { printf '%s\\0' rm \"$@\"; }; "
                    "mv() { printf '%s\\0' mv \"$@\"; };\n" + script)
                self.assertEqual(inspected.returncode, 0, inspected.stderr)
                self.assertEqual(inspected.stdout.split('\0')[:-1],
                                 ['rm', '-rf', str(tree), 'mv',
                                  str(tree.with_suffix('.bak')), str(tree)])
                restored = self.run_cmd('bash', '-eu', '-c', script)
                self.assertEqual(restored.returncode, 0, restored.stderr)
                self.assertEqual((tree / 'repos/example/data').read_text(), 'original package')
                self.assertFalse(tree.with_suffix('.bak').exists())
                self.assertEqual(list((self.repo / 'loads').glob('.extract-*')), [])

    def test_extract_keeps_backup_when_startup_error_api_is_missing(self):
        self.assert_incomplete_build(self.package_build_fixture(None))

    def test_package_archive_replacement_with_native_mv(self):
        tree = self.package_tree()
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        (tree / 'repos/example/data').write_bytes(b'replacement package')
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        with tarfile.open(self.repo / 'package.tar.gz') as archive:
            self.assertEqual(archive.extractfile('straight/repos/example/data').read(), b'replacement package')

    def test_node_failed_verification_is_failure(self):
        for node, npm in [('exit 9\n', 'echo 10.0.0\n'), ('echo v22.0.0\n', 'exit 10\n'),
                          ('echo v22.0.0\n', None), ('echo nonsense\n', 'echo 10.0.0\n')]:
            with self.subTest(node=node, npm=npm):
                self.node_archive(node, npm)
                r = self.setup_cmd('--setup-node')
                self.assertNotEqual(r.returncode, 0, r.stdout)
                self.assertFalse((self.home / '.local/node').is_symlink())

    def test_node_failed_reinstall_preserves_old_version_and_link(self):
        live = self.node_archive()
        r = self.setup_cmd('--setup-node')
        self.assertEqual(r.returncode, 0, r.stderr)
        old = (live / 'bin/node').read_bytes()
        link = (self.home / '.local/node').readlink()
        self.node_archive(node=None)
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.assertEqual((live / 'bin/node').read_bytes(), old)
        self.assertEqual((self.home / '.local/node').readlink(), link)

    def test_node_link_commit_failure_rolls_back(self):
        live = self.node_archive()
        self.assertEqual(self.setup_cmd('--setup-node').returncode, 0)
        old = (live / 'bin/node').read_bytes()
        self.node_archive('echo v22.0.0\n# 新しい配置内容\n')
        self.stub('mv', 'if [ "${!#}" = "$HOME/.local/node" ]; then exit 9; fi\nexec /bin/mv "$@"\n')
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.assertEqual((live / 'bin/node').read_bytes(), old)
        self.assertEqual((self.home / '.local/node').readlink(), live)

    def test_bench_rejects_paths_before_deletion(self):
        fake = self.root / 'bench-repo'
        (fake / 'tests').mkdir(parents=True)
        (fake / 'var/cache/bench').mkdir(parents=True)
        shutil.copyfile(ROOT / 'tests/my-bench-run.sh', fake / 'tests/my-bench-run.sh')
        victim = fake / 'victim'
        victim.mkdir()
        (victim / 'data').write_text('keep')
        r = self.run_cmd('bash', str(fake / 'tests/my-bench-run.sh'), '../victim', '1', str(self.root / 'out'))
        self.assertNotEqual(r.returncode, 0)
        self.assertEqual((victim / 'data').read_text(), 'keep')
        self.assertFalse((self.root / 'out').exists())

    def test_review_does_not_accept_stale_reply(self):
        prompt, reply = self.root / 'prompt', self.root / 'reply'
        prompt.write_text('review')
        reply.write_text('VERDICT: APPROVED\n')
        self.stub('codex', 'exit 0\n')
        r = self.run_cmd('bash', str(ROOT / '.claude/scripts/codex-review.sh'),
                         str(prompt), str(reply), '--resume', 'fixture-id')
        self.assertEqual(r.returncode, 2, r.stdout + r.stderr)
        self.assertEqual(reply.read_text(), 'VERDICT: APPROVED\n')

    def test_review_session_write_failure_is_failure(self):
        prompt, reply = self.root / 'prompt', self.root / 'reply'
        prompt.write_text('review')
        self.stub('codex', 'while [ "$#" -gt 0 ]; do\n'
                  'if [ "$1" = -o ]; then shift; echo "VERDICT: APPROVED" > "$1"; fi\n'
                  'shift\ndone\necho "session id: fixture-id"\n')
        r = self.run_cmd('bash', str(ROOT / '.claude/scripts/codex-review.sh'),
                         str(prompt), str(reply), str(self.root / 'missing/session'))
        self.assertNotEqual(r.returncode, 0, r.stdout)
        self.assertNotIn('OK:', r.stdout)

    def test_fnm_does_not_run_partial_installer(self):
        """転送途中で失敗したインストーラーは、受信済みの行も実行しない。"""
        (self.bin / 'fnm').unlink()
        self.env['PATH'] = str(self.bin)
        (self.bin / 'bash').symlink_to(shutil.which('bash', path=os.defpath))
        self.stub('curl', """: > "$HOME/fetch-started"
echo ': > "$HOME/installer-ran"'
exit 18
""")
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.assertTrue((self.home / 'fetch-started').exists())
        self.assertFalse((self.home / 'installer-ran').exists())

    def test_fnm_install_only_takes_ownership_of_new_directory(self):
        """fnm 本体だけが欠落していても既存バージョンを巻き込まない。"""
        # ホストの fnm にも配布元にもアクセスさせず、導入処理だけを模擬する。
        (self.bin / 'fnm').unlink()
        self.env['PATH'] = str(self.bin)
        for command in ('bash', 'uname', 'find', 'sort', 'tail', 'dirname', 'mkdir', 'cp', 'rm'):
            (self.bin / command).symlink_to(shutil.which(command, path=os.defpath))
        self.stub('fixture-fnm', 'case "$1" in env) echo ":";; esac\n')
        self.env['FIXTURE_FNM'] = str(self.bin / 'fixture-fnm')
        self.stub('curl', """echo 'mkdir -p "$2" && cp "$FIXTURE_FNM" "$2/fnm"'\n""")
        self.stub('node', 'echo v22.0.0\n')
        self.stub('npm', 'echo 10.0.0\n')
        fnm = self.home / '.local/share/fnm'
        sentinel = fnm / 'node-versions/v20/keep'
        for existing in (False, True):
            with self.subTest(existing=existing):
                if existing:
                    sentinel.parent.mkdir(parents=True)
                    sentinel.write_text('keep')
                result = self.setup_cmd('--setup-node')
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertTrue((fnm / 'fnm').is_file())
                result = self.setup_cmd('--uninstall-node')
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(fnm.exists(), existing)
                if existing:
                    self.assertEqual(sentinel.read_text(), 'keep')

    def test_uninstall_node_ignores_linked_fnm_marker(self):
        fnm = self.home / '.local/share/fnm'
        fnm.mkdir(parents=True)
        sentinel = fnm / 'keep'
        sentinel.write_text('keep')
        (fnm / '.installed-by-emacs-setup').symlink_to(sentinel)
        result = self.setup_cmd('--uninstall-node')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(sentinel.is_file())

    def test_fnm_env_and_runtime_failures_propagate(self):
        self.stub('node', 'echo v22.0.0\n')
        self.stub('npm', 'echo 10.0.0\n')
        self.stub('fnm', 'case "$1" in env) echo ":";; esac\n')
        self.assertEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.stub('fnm', 'if [ "$1" = env ]; then echo ":"; exit 9; fi\n')
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.stub('fnm', 'case "$1" in env) echo ":";; esac\n')
        self.stub('npm', 'exit 10\n')
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)

    def test_non_gnu_mv_replaces_existing_archive_and_node_link(self):
        tree = self.package_tree()
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        live = self.node_archive()
        self.assertEqual(self.setup_cmd('--setup-node').returncode, 0)
        # BSD の機能判定と -h を模擬し、実際の移動は fixture 内で GNU mv に委譲する。
        self.stub('mv', 'if [ "$1" = --version ]; then exit 1; fi\n'
                  'if [ "$1" = -fh ]; then shift; exec /bin/mv -Tf "$@"; fi\nexec /bin/mv "$@"\n')
        (tree / 'repos/example/data').write_text('new package')
        result = self.setup_cmd('--packing-package')
        self.assertEqual(result.returncode, 0, result.stderr)
        with tarfile.open(self.repo / 'package.tar.gz') as archive:
            self.assertEqual(archive.extractfile('straight/repos/example/data').read(), b'new package')
        self.node_archive('echo v22.0.0\n# new contents\n')
        result = self.setup_cmd('--setup-node')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.home / '.local/node').readlink(), live)
        self.assertIn('new contents', (live / 'bin/node').read_text())

    def test_ci_cannot_allow_missing_active_mozc(self):
        workflow = (ROOT / '.github/workflows/test.yml').read_text()
        allowed = re.search(r'LOCK_ALLOW_MISSING="([^"]*)"', workflow).group(1).split()
        lock = ROOT / 'loads/straight/versions/default.el'
        entries = dict(re.findall(r'\("([^"\n]+)"\s+\.\s+"([a-f0-9]{40})"\)', lock.read_text()))
        repos = self.root / 'repos'
        for name in entries:
            if name != 'mozc':
                (repos / name).mkdir(parents=True)
        check = runpy.run_path(str(ROOT / 'tests/my-check-lockfile.py'))['check']
        def git_result(args, **_kwargs):
            return entries[Path(args[2]).name] if 'rev-parse' in args else ''
        with mock.patch('subprocess.check_output', side_effect=git_result), contextlib.redirect_stdout(io.StringIO()):
            with self.assertRaisesRegex(ValueError, 'mozc: repo がありません'):
                check(lock, repos, allowed)

    def ship_fixture(self, push_task=True):
        main, bare, worktree = (self.root / name for name in ('main', 'remote.git', 'task'))
        for args in [('git', 'init', '--bare', '--initial-branch=main', str(bare)),
                     ('git', 'init', '--initial-branch=main', str(main)),
                     ('git', '-C', str(main), 'config', 'user.name', 'Fixture'),
                     ('git', '-C', str(main), 'config', 'user.email', 'fixture@example.invalid'),
                     ('git', '-C', str(main), 'commit', '--allow-empty', '-qm', 'base'),
                     ('git', '-C', str(main), 'remote', 'add', 'origin', str(bare)),
                     ('git', '-C', str(main), 'push', '-u', 'origin', 'main'),
                     ('git', '-C', str(main), 'worktree', 'add', '-b', 'fix/fixture', str(worktree), 'origin/main'),
                     ('git', '-C', str(worktree), 'commit', '--allow-empty', '-qm', 'task')]:
            result = self.run_cmd(*args)
            self.assertEqual(result.returncode, 0, result.stderr)
        if push_task:
            self.assertEqual(self.run_cmd('git', '-C', str(worktree), 'push', '-u', 'origin', 'fix/fixture').returncode, 0)
        self.env['GIT_MERGE_AUTOEDIT'] = 'no'
        self.env['GH_ARGS_LOG'] = str(self.root / 'gh-args')
        self.stub('gh', 'printf "%s\n" "$*" >> "$GH_ARGS_LOG"\nif [ "$2" = list ]; then echo 42; fi\n')
        return main, bare, worktree

    def ship_step(self, number, cwd):
        skill = (ROOT / '.claude/skills/x-ship/SKILL.md').read_text()
        section = skill.split(f'### {number}.', 1)[1].split('\n### ', 1)[0]
        script = re.search(r'```bash\n(.*?)\n```', section, re.S).group(1)
        return self.run_cmd('bash', '-c', script, cwd=cwd)

    def record_final_approval(self, worktree, reviewed_head, reviewed_branch='fix/fixture', reviewed_base=None):
        contract = (ROOT / '.claude/skills/x-codex-review-impl/references/final-approval.md').read_text()
        script = re.search(r'```bash\n(.*?)\n```', contract, re.S).group(1)
        self.env['REVIEWED_HEAD'] = reviewed_head
        self.env['REVIEWED_BRANCH'] = reviewed_branch
        self.env['REVIEWED_BASE'] = reviewed_base or self.run_cmd(
            'git', '-C', str(worktree), 'rev-parse', 'HEAD^').stdout.strip()
        return self.run_cmd('bash', '-c', script, cwd=worktree)

    def test_final_approval_records_reviewed_clean_head(self):
        main, _bare, worktree = self.ship_fixture()
        # 実リポジトリと同様、承認記録は Git 管理外にする。
        with (main / '.git/info/exclude').open('a') as stream:
            stream.write('\n.claude/review-state/\n')
        head = self.run_cmd('git', '-C', str(worktree), 'rev-parse', 'HEAD').stdout.strip()
        result = self.record_final_approval(worktree, head)
        self.assertEqual(result.returncode, 0, result.stderr)
        record = worktree / '.claude/review-state/final-approval-fix-fixture'
        self.assertEqual(record.read_text(), head + '\n')
        self.assertEqual(self.run_cmd('git', '-C', str(worktree), 'status', '--porcelain').stdout, '')
        self.assertEqual(self.ship_step(5, worktree).returncode, 0)
        (worktree / 'after-review.txt').write_text('new change\n')
        result = self.ship_step(5, worktree)
        self.assertNotEqual(result.returncode, 0)
        self.assertNotIn('gate: APPROVED', result.stdout)

    def test_final_approval_rejects_changed_head_branch_or_dirty_tree(self):
        main, _bare, worktree = self.ship_fixture()
        head = self.run_cmd('git', '-C', str(worktree), 'rev-parse', 'HEAD').stdout.strip()
        base = self.run_cmd('git', '-C', str(main), 'rev-parse', 'HEAD').stdout.strip()
        record_dir = worktree / '.claude/review-state'
        # 承認後の現在値でレビュー対象をすり替えず、書き込み前に拒否する。
        self.assertNotEqual(self.record_final_approval(worktree, base).returncode, 0)
        self.assertFalse(record_dir.exists())
        self.assertNotEqual(self.record_final_approval(worktree, head, 'fix/other').returncode, 0)
        self.assertFalse(record_dir.exists())
        (worktree / 'unreviewed.txt').write_text('keep user data\n')
        self.assertNotEqual(self.record_final_approval(worktree, head).returncode, 0)
        self.assertFalse(record_dir.exists())
        self.assertEqual((worktree / 'unreviewed.txt').read_text(), 'keep user data\n')

    def test_final_approval_rejects_unintegrated_base(self):
        main, _bare, worktree = self.ship_fixture()
        head = self.run_cmd('git', '-C', str(worktree), 'rev-parse', 'HEAD').stdout.strip()
        result = self.run_cmd('git', '-C', str(main), 'commit', '--allow-empty', '-qm', 'advanced base')
        self.assertEqual(result.returncode, 0, result.stderr)
        base = self.run_cmd('git', '-C', str(main), 'rev-parse', 'HEAD').stdout.strip()
        self.assertNotEqual(self.record_final_approval(worktree, head, reviewed_base=base).returncode, 0)
        self.assertFalse((worktree / '.claude/review-state').exists())

    def test_final_approval_and_ship_gate_reject_git_status_failure(self):
        main, _bare, worktree = self.ship_fixture()
        with (main / '.git/info/exclude').open('a') as stream:
            stream.write('\n.claude/review-state/\n')
        head = self.run_cmd('git', '-C', str(worktree), 'rev-parse', 'HEAD').stdout.strip()
        self.assertEqual(self.record_final_approval(worktree, head).returncode, 0)
        record = worktree / '.claude/review-state/final-approval-fix-fixture'
        record.unlink()
        self.env['FINAL_APPROVAL_REAL_GIT'] = shutil.which('git')
        self.stub('git', 'if [ "$1" = status ]; then exit 17; fi\nexec "$FINAL_APPROVAL_REAL_GIT" "$@"\n')
        # 空 stdout を clean と誤認せず、Git の失敗を伝播する。
        self.assertNotEqual(self.record_final_approval(worktree, head).returncode, 0)
        self.assertFalse(record.exists())
        record.write_text(head + '\n')
        result = self.ship_step(5, worktree)
        self.assertNotEqual(result.returncode, 0)
        self.assertNotIn('gate: APPROVED', result.stdout)

    def test_ship_independent_shells_push_ci_and_cleanup(self):
        main, bare, worktree = self.ship_fixture()
        self.assertEqual(self.ship_step(6, worktree).returncode, 0)
        message = self.run_cmd('git', '-C', str(main), 'log', '-1', '--format=%B').stdout
        self.assertEqual(message.strip(), "Merge branch 'fix/fixture'\n\ntask")
        merged = self.run_cmd('git', '-C', str(main), 'rev-parse', 'HEAD').stdout.strip()
        result = self.ship_step(7, worktree)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'rev-parse', 'main').stdout.strip(), merged)
        args = (self.root / 'gh-args').read_text()
        self.assertIn(f'--commit {merged}', args)
        self.assertIn('--workflow test.yml --event push', args)
        self.assertIn('run watch 42 --exit-status', args)
        result = self.ship_step(8, worktree)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(worktree.exists())
        self.assertNotEqual(self.run_cmd('git', '-C', str(main), 'show-ref', '--verify', 'refs/heads/fix/fixture').returncode, 0)
        self.assertNotEqual(self.run_cmd('git', '-C', str(bare), 'show-ref', '--verify', 'refs/heads/fix/fixture').returncode, 0)

    def test_ship_no_push_state_survives_independent_shells(self):
        main, bare, worktree = self.ship_fixture()
        remote_head = self.run_cmd('git', '-C', str(bare), 'rev-parse', 'main').stdout
        self.env['SHIP_PUSH'] = 'no'
        self.assertEqual(self.ship_step(6, worktree).returncode, 0)
        del self.env['SHIP_PUSH']
        self.assertEqual(self.ship_step(7, worktree).returncode, 0)
        self.assertFalse((self.root / 'gh-args').exists())
        # --no-push の後片付けはリモートへ接続できなくても成立する。
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'remote', 'set-url',
                                      'origin', str(self.root / 'unavailable.git')).returncode, 0)
        self.assertEqual(self.ship_step(8, worktree).returncode, 0)
        self.assertFalse(worktree.exists())
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'rev-parse', 'main').stdout, remote_head)
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'show-ref', '--verify', 'refs/heads/fix/fixture').returncode, 0)

    def test_ship_cleanup_accepts_remote_branch_already_deleted(self):
        main, bare, worktree = self.ship_fixture()
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'branch', 'fix/other').returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'push', 'origin', 'fix/other').returncode, 0)
        other_head = self.run_cmd('git', '-C', str(main), 'rev-parse', 'fix/other').stdout
        self.assertEqual(self.ship_step(6, worktree).returncode, 0)
        self.assertEqual(self.ship_step(7, worktree).returncode, 0)
        # GitHub の自動削除を再現し、ローカルには古い追跡 ref を残す。
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'update-ref', '-d',
                                      'refs/heads/fix/fixture').returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'show-ref', '--verify',
                                      'refs/remotes/origin/fix/fixture').returncode, 0)
        result = self.ship_step(8, worktree)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(worktree.exists())
        for ref in ('refs/heads/fix/fixture', 'refs/remotes/origin/fix/fixture'):
            self.assertNotEqual(self.run_cmd('git', '-C', str(main), 'show-ref', '--verify', ref).returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'rev-parse', 'fix/other').stdout, other_head)
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'rev-parse', 'fix/other').stdout, other_head)

    def test_ship_cleanup_preserves_new_remote_commit(self):
        main, bare, worktree = self.ship_fixture()
        self.assertEqual(self.ship_step(6, worktree).returncode, 0)
        self.assertEqual(self.ship_step(7, worktree).returncode, 0)
        # マージ後、別の作業者がリモートのタスクブランチに追加コミットした場合。
        extra = self.run_cmd('git', '-C', str(main), 'commit-tree', 'HEAD^{tree}',
                             '-p', 'fix/fixture', '-m', 'other').stdout.strip()
        self.assertTrue(extra)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'push', 'origin',
                                      f'{extra}:refs/heads/fix/fixture').returncode, 0)
        self.assertNotEqual(self.ship_step(8, worktree).returncode, 0)
        self.assertTrue(worktree.exists())
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'rev-parse', 'fix/fixture').stdout.strip(), extra)

    def test_ship_cleanup_remote_failure_preserves_task(self):
        main, _bare, worktree = self.ship_fixture()
        self.assertEqual(self.ship_step(6, worktree).returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'remote', 'set-url',
                                      'origin', str(self.root / 'unavailable.git')).returncode, 0)
        result = self.ship_step(8, worktree)
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue(worktree.exists())
        self.assertEqual(self.run_cmd('git', '-C', str(worktree), 'rev-parse', '--abbrev-ref',
                                      '@{upstream}').stdout.strip(), 'origin/fix/fixture')

    def test_ship_cleanup_remote_delete_rejection_is_not_success(self):
        main, bare, worktree = self.ship_fixture()
        self.assertEqual(self.ship_step(6, worktree).returncode, 0)
        hook = bare / 'hooks/pre-receive'
        hook.write_text('#!/bin/sh\nexit 1\n')
        hook.chmod(0o755)
        result = self.ship_step(8, worktree)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'show-ref', '--verify',
                                      'refs/heads/fix/fixture').returncode, 0)

    def test_ship_rejects_main_advanced_before_step(self):
        main, _bare, worktree = self.ship_fixture()
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'commit', '--allow-empty', '-qm', 'concurrent main').returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'push', 'origin', 'main').returncode, 0)
        head = self.run_cmd('git', '-C', str(main), 'rev-parse', 'HEAD').stdout
        result = self.ship_step(6, worktree)
        self.assertNotEqual(result.returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'rev-parse', 'HEAD').stdout, head)
        self.assertTrue(worktree.exists())

    def test_ship_no_push_cleans_task_tracking_origin_main(self):
        main, bare, worktree = self.ship_fixture(push_task=False)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'branch', '--track', 'fix/other', 'origin/main').returncode, 0)
        remote_head = self.run_cmd('git', '-C', str(bare), 'rev-parse', 'main').stdout
        self.env['SHIP_PUSH'] = 'no'
        self.assertEqual(self.ship_step(6, worktree).returncode, 0)
        self.assertEqual(self.ship_step(7, worktree).returncode, 0)
        result = self.ship_step(8, worktree)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(worktree.exists())
        self.assertNotEqual(self.run_cmd('git', '-C', str(main), 'show-ref', '--verify', 'refs/heads/fix/fixture').returncode, 0)
        self.assertNotEqual(self.run_cmd('git', '-C', str(bare), 'show-ref', '--verify', 'refs/heads/fix/fixture').returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(bare), 'rev-parse', 'main').stdout, remote_head)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'rev-parse', 'fix/other').stdout, remote_head)
        self.assertEqual(self.run_cmd('git', '-C', str(main), 'rev-parse', '--abbrev-ref', 'fix/other@{upstream}').stdout.strip(), 'origin/main')

    def test_ship_cleanup_rejects_unmerged_task_without_changing_upstream(self):
        main, _bare, worktree = self.ship_fixture(push_task=False)
        # マージしていない状態で、後片付けに必要なタスク情報だけを保存する。
        result = self.run_cmd('bash', '-c',
                              'printf "MAIN_ROOT=%q\\nTASK_BRANCH=%q\\nTASK_WORKTREE=%q\\nSHIP_PUSH=no\\n" '
                              '"$1" fix/fixture "$2" > "$(git rev-parse --absolute-git-dir)/ship-state"',
                              'fixture', str(main), str(worktree), cwd=worktree)
        self.assertEqual(result.returncode, 0, result.stderr)
        result = self.ship_step(8, worktree)
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue(worktree.exists())
        self.assertEqual(self.run_cmd('git', '-C', str(worktree), 'rev-parse', '--abbrev-ref', '@{upstream}').stdout.strip(), 'origin/main')

    def test_node_active_path_states(self):
        live = self.node_archive()
        active = self.home / '.local/node'
        for kind in ('file', 'directory', 'broken-link', 'other-version'):
            with self.subTest(kind=kind):
                if active.is_symlink() or active.is_file():
                    active.unlink()
                elif active.is_dir():
                    active.rmdir()
                if kind == 'file':
                    active.write_text('keep')
                elif kind == 'directory':
                    active.mkdir()
                else:
                    active.symlink_to(self.home / kind)
                result = self.setup_cmd('--setup-node')
                if kind in ('file', 'directory'):
                    self.assertNotEqual(result.returncode, 0)
                    self.assertFalse(active.is_symlink())
                else:
                    self.assertEqual(result.returncode, 0, result.stderr)
                    self.assertEqual(active.readlink(), live)

    def test_uninstall_node_preserves_unrelated_directories(self):
        active = self.home / '.local/node'
        base = self.home / '.local/share/nodejs'
        for relative in ('custom', 'nested/node-v22.0.0-linux-x64', 'node-v22.0.0-linux-x64.bak'):
            with self.subTest(relative=relative):
                target = base / relative
                target.mkdir(parents=True)
                sentinel = target / 'keep'
                sentinel.write_text('keep')
                active.symlink_to(target)
                result = self.setup_cmd('--uninstall-node')
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertTrue(sentinel.is_file())
                self.assertTrue(active.is_symlink())
                self.assertEqual(active.readlink(), target)
                active.unlink()

    def test_node_install_preserves_linked_install_base(self):
        """導入先のリンクをたどって別の場所の同版を置き換えない。"""
        live = self.node_archive()
        external = self.root / 'external-nodejs'
        sentinel = external / live.name / 'keep'
        sentinel.parent.mkdir(parents=True)
        sentinel.write_text('keep')
        live.parent.parent.mkdir(parents=True)
        live.parent.symlink_to(external)
        active = self.home / '.local/node'
        active.symlink_to('previous-node')
        result = self.setup_cmd('--setup-node')
        self.assertTrue(sentinel.is_file())
        self.assertEqual(sentinel.read_text(), 'keep')
        self.assertEqual(live.parent.readlink(), external)
        self.assertEqual(active.readlink(), Path('previous-node'))
        self.assertNotEqual(result.returncode, 0)

    def test_uninstall_node_preserves_linked_install_base(self):
        base = self.home / '.local/share/nodejs'
        base.parent.mkdir(parents=True)
        external = self.root / 'external-nodejs'
        target = external / 'node-v22.0.0-linux-x64'
        target.mkdir(parents=True)
        base.symlink_to(external)
        active = self.home / '.local/node'
        active.symlink_to(base / target.name)
        result = self.setup_cmd('--uninstall-node')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(target.is_dir())
        self.assertTrue(base.is_symlink())
        self.assertTrue(active.is_symlink())

    def test_uninstall_node_does_not_assume_unreadable_base_is_empty(self):
        base = self.home / '.local/share/nodejs'
        base.mkdir(parents=True)
        (self.home / '.local/node').symlink_to(base / 'missing')
        self.stub('ls', 'exit 9\n')
        result = self.setup_cmd('--uninstall-node')
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue(base.is_dir())

    def test_uninstall_node_preserves_link_if_removal_fails(self):
        live = self.node_archive()
        self.assertEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.stub('rm', 'if [ "$1" = -rf ]; then exit 9; fi\nexec /bin/rm "$@"\n')
        self.assertNotEqual(self.setup_cmd('--uninstall-node').returncode, 0)
        self.assertTrue((live / 'bin/node').is_file())
        self.assertTrue((self.home / '.local/node/bin/node').is_file())

    def test_uninstall_node_removes_link_whose_target_parent_is_missing(self):
        # readlink -f はリンク先の親ディレクトリが無いと失敗する。set -e で黙って止まらず、
        # リンクを消して正常終了する。
        active = self.home / '.local/node'
        active.parent.mkdir(parents=True, exist_ok=True)
        active.symlink_to(self.home / '.local/share/nodejs/missing-parent/node-v0')
        result = self.setup_cmd('--uninstall-node')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn('Removed symlink', result.stdout)
        self.assertFalse(active.is_symlink())
        self.assertFalse(active.exists())

    def test_uninstall_node_fails_closed_when_readlink_is_broken(self):
        # readlink 自体の故障は dangling link と区別し、リンクを残して非ゼロ終了する。
        active = self.home / '.local/node'
        active.parent.mkdir(parents=True, exist_ok=True)
        active.symlink_to(self.home / '.local/share/nodejs/missing-parent/node-v0')
        self.stub('readlink', 'exit 9\n')
        result = self.setup_cmd('--uninstall-node')
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue(active.is_symlink())

    def test_uninstall_node_keeps_install_when_canonicalize_fails(self):
        # 実在するリンク先の正規化に失敗したら、リンクも実体も残して非ゼロ終了する。
        live = self.node_archive()
        self.assertEqual(self.setup_cmd('--setup-node').returncode, 0)
        active = self.home / '.local/node'
        self.assertEqual(active.readlink(), live)
        self.stub('readlink', 'case "$1" in -f) exit 9;; esac\nexec /usr/bin/readlink "$@"\n')
        result = self.setup_cmd('--uninstall-node')
        self.assertNotEqual(result.returncode, 0)
        self.assertTrue(active.is_symlink())
        self.assertTrue((live / 'bin/node').exists())

    def test_node_placement_and_rollback_failures(self):
        live = self.node_archive()
        self.assertEqual(self.setup_cmd('--setup-node').returncode, 0)
        old = (live / 'bin/node').read_bytes()
        self.node_archive('echo v22.0.0\n# replacement\n')
        self.stub('mv', 'for arg in "$@"; do case "$arg" in */.install-*/node-*) exit 9;; esac; done\nexec /bin/mv "$@"\n')
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.assertEqual((live / 'bin/node').read_bytes(), old)
        self.stub('mv', 'for arg in "$@"; do case "$arg" in */.install-*/node-*|*.bak) if [ -e "$arg" ]; then exit 9; fi;; esac; done\nexec /bin/mv "$@"\n')
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.assertEqual((Path(str(live) + '.bak') / 'bin/node').read_bytes(), old)

    def test_node_move_completed_then_failed_or_signalled_restores_state(self):
        for kind in ('same-version', 'other-version', 'broken-link', 'absent'):
            phases = ('backup', 'install', 'link') if kind == 'same-version' else ('install', 'link')
            for phase in phases:
                for mode in ('error', 'INT', 'TERM'):
                    with self.subTest(kind=kind, phase=phase, mode=mode):
                        shutil.rmtree(self.home / '.local', ignore_errors=True)
                        live = self.node_archive()
                        active = self.home / '.local/node'
                        old_tree = live if kind == 'same-version' else live.parent / 'old-version'
                        if kind in ('same-version', 'other-version'):
                            old_tree.mkdir(parents=True)
                            (old_tree / 'precious').write_bytes(b'old node installation')
                            old_link = Path('share/nodejs') / old_tree.name
                        else:
                            old_link = Path('missing-node')
                        if kind != 'absent':
                            active.symlink_to(old_link)
                        destination = {'backup': Path(str(live) + '.bak'),
                                       'install': live, 'link': active}[phase]
                        marker = self.fail_after_move(destination, mode)
                        result = self.setup_cmd('--setup-node')
                        self.assertNotEqual(result.returncode, 0, result.stdout)
                        if mode != 'error':
                            self.assertEqual(result.returncode, {'INT': 130, 'TERM': 143}[mode])
                        self.assertTrue(marker.exists(), '故障点へ到達していない')
                        if kind == 'absent':
                            self.assertFalse(active.is_symlink())
                            self.assertFalse(active.exists())
                        else:
                            self.assertTrue(active.is_symlink(), result.stderr)
                            self.assertEqual(active.readlink(), old_link)
                        if kind in ('same-version', 'other-version'):
                            self.assertEqual((old_tree / 'precious').read_bytes(), b'old node installation')
                        if kind != 'same-version':
                            self.assertFalse(live.exists())
                        self.assertFalse(Path(str(live) + '.bak').exists())

    def test_node_archive_paths_match_filename(self):
        root = self.node_archive().name
        archive = next((self.home / '.local/downloads/node').glob('*.tar.xz'))
        for paths, error in ((['invalid'], '最上位ディレクトリ'),
                             ([root.replace('v22', 'v21')], 'tarball 名と内容の版'),
                             ([root + '/file', 'other/file'], '別の最上位パス'),
                             ([root + '/./file'], '不正な相対パス'),
                             ([root + '/../file'], '不正な相対パス')):
            with self.subTest(paths=paths):
                with tarfile.open(archive, 'w:xz') as tar:
                    for path in paths:
                        tar.addfile(tarfile.TarInfo(path))
                result = self.setup_cmd('--setup-node')
                self.assertNotEqual(result.returncode, 0)
                self.assertIn(error, result.stderr)
        archive.write_bytes(b'broken')
        result = self.setup_cmd('--setup-node')
        self.assertNotEqual(result.returncode, 0)
        self.assertNotIn('Traceback', result.stderr)

    def test_node_archive_links_cannot_escape(self):
        live = self.node_archive()
        archive = next((self.home / '.local/downloads/node').glob('*.tar.xz'))
        for kind in (tarfile.SYMTYPE, tarfile.LNKTYPE):
            with self.subTest(kind=kind):
                with tarfile.open(archive, 'w:xz') as tar:
                    link = tarfile.TarInfo(live.name + '/escape')
                    link.type = kind
                    link.linkname = '../../outside'
                    tar.addfile(link)
                self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
                self.assertFalse(live.exists())

    def test_node_internal_leaf_symlink_is_supported(self):
        self.env['TAR_OPTIONS'] = '--verbose'
        live = self.node_archive()
        src = self.root / 'node-src'
        (src / 'lib').mkdir()
        (src / 'bin/npm').rename(src / 'lib/npm-cli')
        (src / 'bin/npm').symlink_to('../lib/npm-cli')
        archive = next((self.home / '.local/downloads/node').glob('*.tar.xz'))
        with tarfile.open(archive, 'w:xz') as tar:
            tar.add(src, arcname=live.name)
        result = self.setup_cmd('--setup-node')
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_node_rejects_members_below_archive_symlink(self):
        live = self.node_archive()
        archive = next((self.home / '.local/downloads/node').glob('*.tar.xz'))
        with tarfile.open(archive, 'w:xz') as tar:
            link = tarfile.TarInfo(live.name + '/alias')
            link.type, link.linkname = tarfile.SYMTYPE, '.'
            tar.addfile(link)
            entry = tarfile.TarInfo(live.name + '/alias/data')
            entry.size = 4
            tar.addfile(entry, io.BytesIO(b'data'))
        self.assertNotEqual(self.setup_cmd('--setup-node').returncode, 0)
        self.assertFalse(live.exists())

    def test_extract_keeps_eln_symlink_and_arbitrary_siblings(self):
        self.package_tree()
        external = self.root / 'external-cache'
        external.mkdir()
        (external / 'keep').write_text('keep')
        package = self.repo / 'var/cache'
        package.mkdir(parents=True)
        (package / 'eln-cache').symlink_to(external)
        (package / 'unknown-data').write_bytes(b'unrecoverable')
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        self.assertEqual(self.setup_cmd('--extract-package').returncode, 0)
        self.assertTrue((package / 'eln-cache').is_symlink())
        self.assertEqual((external / 'keep').read_text(), 'keep')
        self.assertEqual((package / 'unknown-data').read_bytes(), b'unrecoverable')

    def test_extract_keeps_eln_cache_under_linked_parents(self):
        """現行・旧配置とも、親のリンクを越えてキャッシュを削除しない。"""
        self.package_tree()
        self.assertEqual(self.setup_cmd('--packing-package').returncode, 0)
        for part in ('var', 'var/cache', 'var/package', 'var/packages'):
            with self.subTest(part=part):
                link = self.repo / part
                external = self.root / 'external' / link.name
                base = external / 'cache' if part == 'var' else external
                marker = base / 'eln-cache/keep'
                marker.parent.mkdir(parents=True)
                marker.write_text('keep')
                link.parent.mkdir(parents=True, exist_ok=True)
                link.symlink_to(external)
                result = self.setup_cmd('--extract-package')
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertTrue(link.is_symlink())
                link.unlink()
                self.assertTrue(marker.is_file())
                self.assertEqual(marker.read_text(), 'keep')

    def test_review_publication_failure_restores_all_old_outputs(self):
        prompt, reply, session = (self.root / name for name in ('prompt', 'reply', 'session'))
        prompt.write_text('review')
        for path in (reply, Path(str(reply) + '.log'), session):
            path.write_text('old ' + path.name)
        self.stub('codex', 'while [ "$#" -gt 0 ]; do if [ "$1" = -o ]; then shift; echo NEW > "$1"; fi; shift; done\necho "session id: new-id"\n')
        self.env['FAIL_DEST'] = str(session)
        self.stub('mv', 'if [ "${!#}" = "$FAIL_DEST" ]; then exit 9; fi\nexec /bin/mv "$@"\n')
        result = self.run_cmd('bash', str(ROOT / '.claude/scripts/codex-review.sh'), str(prompt), str(reply), str(session))
        self.assertNotEqual(result.returncode, 0)
        for path in (reply, Path(str(reply) + '.log'), session):
            self.assertEqual(path.read_text(), 'old ' + path.name)

    def test_review_move_completed_then_failed_or_signalled_restores_outputs(self):
        prompt, reply, session = (self.root / name for name in ('prompt', 'reply', 'session'))
        prompt.write_text('review')
        outputs = (reply, Path(str(reply) + '.log'), session)
        self.stub('codex', 'while [ "$#" -gt 0 ]; do if [ "$1" = -o ]; then shift; echo NEW > "$1"; fi; shift; done\necho "session id: new-id"\n')
        for existing in (True, False):
            for destination in outputs:
                for mode in ('error', 'INT', 'TERM'):
                    with self.subTest(existing=existing, destination=destination.name, mode=mode):
                        for path in outputs:
                            path.unlink(missing_ok=True)
                            if existing:
                                path.write_text('old ' + path.name)
                        marker = self.fail_after_move(destination, mode)
                        result = self.run_cmd('bash', str(ROOT / '.claude/scripts/codex-review.sh'),
                                              str(prompt), str(reply), str(session))
                        self.assertNotEqual(result.returncode, 0, result.stdout)
                        if mode != 'error':
                            self.assertEqual(result.returncode, {'INT': 130, 'TERM': 143}[mode])
                        self.assertTrue(marker.exists(), '故障点へ到達していない')
                        for path in outputs:
                            if existing:
                                self.assertEqual(path.read_text(), 'old ' + path.name)
                            else:
                                self.assertFalse(path.exists())

    def test_bench_manifest_excludes_failed_and_stale_trials(self):
        out = self.root / 'out'
        raw = out / 'raw/bare-run-abc123'
        raw.mkdir(parents=True)
        (raw / 'bare-1.log').write_text('MY_BENCH t1_window_setup=0.1\n')
        (raw / 'bare-2.log').write_text('MY_BENCH t1_window_setup=99.0\ninvalid: failed\n')
        (out / 'raw/bare-99.log').write_text('MY_BENCH t1_window_setup=999.0\n')
        (out / 'bare-manifest.tsv').write_text('raw/bare-run-abc123/bare-1.log\t100\n')
        result = self.run_cmd('bash', str(ROOT / 'tests/my-bench-summarize.sh'), str(out))
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn('t1_window_setup bare n=1 min=0.1000', result.stdout)
        self.assertNotIn('99.0000', result.stdout)

    def test_bench_rejects_unsafe_outputs_before_measurement(self):
        """作業場所に入る出力と、集計できない出力先外の生ログを計測前に拒否する。"""
        self.env.update(BENCH_REPO_ROOT=str(self.root), LOADAVG_MAX='100000', RETRY_MAX='0')
        self.stub('script', 'echo "MY_BENCH t1_window_setup=0.1"\n')
        bench = self.root / 'var/cache/bench'
        alias, external = self.root / 'alias', self.root / 'external'
        # manifest だけ、または生ログだけが作業場所に入るケースも含める。
        (bench / 'now/results').mkdir(parents=True)
        alias.symlink_to(bench / 'now/results')
        (alias / 'raw').symlink_to(self.root / 'logs')
        external.mkdir()
        (external / 'raw').symlink_to(bench / 'bare/logs')
        out_dir = self.root / 'results'
        out_dir.mkdir()
        (out_dir / 'raw').symlink_to(self.root / 'results-logs')
        for out in (bench / 'bare', Path('var/cache/bench/now/results'), alias, external, out_dir):
            with self.subTest(out=out):
                manifest = self.root / out / 'bare-manifest.tsv'
                log = self.root / out / 'raw/previous.log'
                log.parent.resolve().mkdir(parents=True, exist_ok=True)
                manifest.write_text('previous')
                log.write_text('keep')
                result = self.run_cmd('bash', str(ROOT / 'tests/my-bench-run.sh'),
                                      'bare', '1', str(out), cwd=self.root)
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual(manifest.read_text(), 'previous')
                self.assertEqual(log.read_text(), 'keep')
                self.assertEqual(list(log.parent.iterdir()), [log])

    def test_failed_bench_rerun_preserves_previous_manifest(self):
        fake = self.root / 'bench-repo'
        (fake / 'tests').mkdir(parents=True)
        script = fake / 'tests/my-bench-run.sh'
        shutil.copyfile(ROOT / 'tests/my-bench-run.sh', script)
        self.env.update(LOADAVG_MAX='100000', RETRY_MAX='0')
        self.stub('script', 'echo "MY_BENCH t1_window_setup=0.1"\n')
        # 出力先自体のリンクと、出力先内を指す raw のリンクは集計できる。
        target = fake / 'var/cache/bench/bare-results'
        (target / 'logs').mkdir(parents=True)
        (target / 'raw').symlink_to('logs')
        out = self.root / 'out'
        out.symlink_to(target)
        # 相対パスで起動しても CDPATH 上の別プロジェクトに作業場所を作らない。
        (self.home / 'tests').mkdir()
        self.env['CDPATH'] = str(self.home)
        result = self.run_cmd('bash', 'tests/my-bench-run.sh', 'bare', '1', str(out), cwd=fake)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue((fake / 'var/cache/bench/bare/run-bench.sh').is_file())
        summary = self.run_cmd('bash', str(ROOT / 'tests/my-bench-summarize.sh'), str(out))
        self.assertEqual(summary.returncode, 0, summary.stderr)
        manifest = (out / 'bare-manifest.tsv').read_bytes()
        log_path = out / manifest.decode().split('\t')[0]
        log = log_path.read_bytes()
        self.stub('script', 'exit 9\n')
        self.assertNotEqual(self.run_cmd('bash', str(script), 'bare', '1', str(out)).returncode, 0)
        self.assertEqual((out / 'bare-manifest.tsv').read_bytes(), manifest)
        self.assertEqual(log_path.read_bytes(), log)

    @unittest.skipUnless(platform.system() == 'Linux', '実 pty の計測は Linux 専用')
    def test_bench_runs_with_spaces_and_quotes_in_paths(self):
        """実 script/pty を通し、実行ファイル名と checkout の境界を検査する。"""
        fake = self.root / 'bench repo \'日本語\' "quoted"'
        (fake / 'tests').mkdir(parents=True)
        script = fake / 'tests/my-bench-run.sh'
        shutil.copyfile(ROOT / 'tests/my-bench-run.sh', script)
        (fake / 'early-init.el').write_text(';;; -*- lexical-binding: t; -*-\n')
        self.assertEqual(self.run_cmd('git', 'init', '-q', str(fake)).returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(fake), 'add', '.').returncode, 0)
        # 作業ツリー内での計測にも、未ステージの変更を反映する。
        (fake / 'early-init.el').write_text(';;; 未ステージの変更\n')
        emacs = self.bin / 'fixture emacs'
        emacs.write_text('#!/bin/sh\nprintf "%s\\n" "$HOME" > "$HOME/observed-home"\n'
                         'printf "MY_BENCH t1_window_setup=0.1\\nMY_BENCH end\\n"\n')
        emacs.chmod(0o755)
        cache = self.root / 'cache dir/straight'
        cache.mkdir(parents=True)
        self.env.update(LOADAVG_MAX='100000', RETRY_MAX='0', EMACS=str(emacs),
                        BENCH_REPO_ROOT=fake.name, STRAIGHT_DIR='cache dir/straight')
        out = self.root / 'out space'
        for mode in ('bare', 'now'):
            with self.subTest(mode=mode):
                result = self.run_cmd('bash', str(script), mode, '1', str(out), cwd=self.root)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(len((out / f'{mode}-manifest.tsv').read_text().splitlines()), 1)
                bench = fake / 'var/cache/bench' / mode
                self.assertEqual((bench / 'observed-home').read_text().strip(), str(bench))
                if mode == 'now':
                    self.assertTrue((bench / 'loads/straight').samefile(cache))
                    self.assertEqual((bench / 'my-bench-early-init-real.el').read_text(),
                                     (fake / 'early-init.el').read_text())

    def test_lockfile_checker_rejects_malformed_envelope(self):
        """ペアを読み出せても外側のリストや末尾が壊れていれば失敗にする。"""
        check = runpy.run_path(str(ROOT / 'tests/my-check-lockfile.py'))['check']
        repos = self.root / 'repos'
        repos.mkdir()
        lock = self.root / 'lock.el'
        pair = '("example" . "' + '0' * 40 + '")'
        for template in ('({}\n:epsilon', '({}))\n:epsilon', '(({}))\n:epsilon',
                         '{}\n:epsilon', '({})', '({})\n:epsilon:epsilon'):
            with self.subTest(template=template):
                lock.write_text(template.format(pair))
                with self.assertRaisesRegex(ValueError, '形式が不正'):
                    check(lock, repos, ['example'])

    def test_lockfile_checker_detects_drift_missing_and_unlocked(self):
        check = runpy.run_path(str(ROOT / 'tests/my-check-lockfile.py'))['check']
        repos = self.root / 'repos'
        repo = repos / 'example'
        repo.mkdir(parents=True)
        self.assertEqual(self.run_cmd('git', 'init', '-q', str(repo)).returncode, 0)
        self.assertEqual(self.run_cmd('git', '-C', str(repo), '-c', 'user.name=Fixture', '-c', 'user.email=fixture@example.invalid', 'commit', '--allow-empty', '-qm', 'fixture').returncode, 0)
        head = self.run_cmd('git', '-C', str(repo), 'rev-parse', 'HEAD').stdout.strip()
        lock = self.root / 'lock.el'
        lock.write_text(f'(("example" . "{head}"))\n:epsilon\n')
        with contextlib.redirect_stdout(io.StringIO()):
            check(lock, repos)
            # 利用者の Git 設定で表示を抑えていても未追跡ファイルは検出する。
            self.assertEqual(self.run_cmd('git', '-C', str(repo), 'config',
                                          'status.showUntrackedFiles', 'no').returncode, 0)
            (repo / 'dirty').write_text('dirty')
            with self.assertRaisesRegex(ValueError, '未コミット変更'):
                check(lock, repos)
            (repo / 'dirty').unlink()
            lock.write_text('(("example" . "' + '0' * 40 + '"))\n:epsilon\n')
            with self.assertRaises(ValueError):
                check(lock, repos)
            shutil.rmtree(repo)
            with self.assertRaises(ValueError):
                check(lock, repos)
            check(lock, repos, ['example'])
            (repos / 'unlocked').mkdir()
            with self.assertRaises(ValueError):
                check(lock, repos, ['example'])


if __name__ == '__main__':
    unittest.main()
