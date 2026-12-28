#!/usr/bin/env python3
"""単一ファイル測定で、不完全な0終了ログを成功扱いしない回帰。"""

import contextlib
import ctypes
import io
import itertools
import json
import os
from pathlib import Path
import runpy
import signal
import subprocess
import sys
import tempfile
import time
import types
import unittest
from unittest import mock

PERFORMANCE = Path(__file__).resolve().parent / "performance"
with mock.patch.object(sys, "path", [str(PERFORMANCE), *sys.path]):
    SINGLE = runpy.run_path(str(PERFORMANCE / "run-single-live.py"))
    LSP = runpy.run_path(str(PERFORMANCE / "run-lsp-live.py"))
ASSESS = SINGLE["assess_log"]


def phase_log(phase):
    """実ドライバーの終端部分だけを模したログを返す。"""
    return (f"LARGE_FILE phase={phase} mode=c-mode source_lines=100000 chars=2848882\n"
            f"LARGE_FILE phase={phase} max_rss_kib=200000\n"
            "passed  1/1  my-test-large-file-live-edit-save-reopen (1.0 sec)\n"
            "Ran 1 tests, 1 results as expected, 0 unexpected (1.0 sec)\n")


class SingleLiveLogTests(unittest.TestCase):
    """write/read の完走とエラー不在をそれぞれ必須にする。"""

    complete = phase_log("write") + phase_log("read")

    def assert_rejected(self, text, code=0, timeout=False):
        result = ASSESS(text, code, timeout)
        self.assertFalse(result["valid_performance_measurement"])
        self.assertFalse(result["save_reopen_hash_verified"])

    def test_complete_both_phases(self):
        result = ASSESS(self.complete, 0)
        self.assertTrue(result["valid_performance_measurement"])
        self.assertTrue(result["save_reopen_hash_verified"])

    def test_zero_exit_without_completion(self):
        self.assert_rejected("")
        self.assert_rejected(phase_log("write"))
        self.assert_rejected(self.complete.replace("LARGE_FILE phase=read max_rss_kib=200000\n", ""))

    def test_rss_without_ert_success(self):
        for fragment in ("passed  1/1  my-test-large-file-live-edit-save-reopen (1.0 sec)\n",
                         "Ran 1 tests, 1 results as expected, 0 unexpected (1.0 sec)\n"):
            with self.subTest(fragment=fragment):
                self.assert_rejected(self.complete.replace(fragment, ""))

    def test_zero_exit_with_async_or_warning(self):
        for error in ("LARGE_FILE unexpected-async-errors=(timer)\n",
                      "Error running timer: fixture\n",
                      "error in process filter: fixture\n",
                      "Error in process sentinel: fixture\n",
                      "An error occurred in diff-hl--update: fixture\n",
                      "LARGE_FILE unexpected-warnings=(fixture)\n",
                      "Warning (fixture): test\n",
                      "Error (fixture): test\n",
                      "Emergency (fixture): test\n"):
            with self.subTest(error=error):
                self.assert_rejected(self.complete + error)

    def test_nonzero_timeout_or_incomplete_imenu(self):
        self.assert_rejected(self.complete, code=1)
        self.assert_rejected(self.complete, timeout=True)
        self.assert_rejected(self.complete + "imenu-max-index-time exceeded\n")


@unittest.skipUnless(hasattr(os, "pidfd_open"), "Linux の pidfd が必要")
class DriverLifecycleTests(unittest.TestCase):
    """実プロセスを起動し、失敗・中止時の孫プロセスまでの終了を確認する。"""

    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory(prefix="emacs-driver-lifecycle-")
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)

    def single_argv(self, output):
        return ["run-single-live.py", "--straight-dir", str(self.root / "straight"),
                "--output-dir", str(output), "--mode", "c-mode"]

    def test_existing_output_is_preserved(self):
        output = self.root / "existing"
        output.mkdir()
        saved = {"c-mode.log": b"old log", "summary.json": b"old success"}
        for name, content in saved.items():
            (output / name).write_bytes(content)
        with mock.patch.object(sys, "argv", self.single_argv(output)), \
             mock.patch("subprocess.Popen") as launch, contextlib.redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit) as error:
                SINGLE["main"]()
        self.assertEqual(error.exception.code, 2)
        launch.assert_not_called()
        self.assertEqual({p.name: p.read_bytes() for p in output.iterdir()}, saved)

    def test_log_is_opened_before_child_starts(self):
        output = self.root / "unwritable-log"
        real_open = Path.open

        def open_log(path, *args, **kwargs):
            if path == output / "c-mode.log":
                raise OSError("fixture: log open failed")
            return real_open(path, *args, **kwargs)

        with mock.patch.object(sys, "argv", self.single_argv(output)), \
             mock.patch.object(Path, "open", open_log), mock.patch("subprocess.Popen") as launch:
            with self.assertRaisesRegex(OSError, "log open failed"):
                SINGLE["main"]()
        launch.assert_not_called()

    @contextlib.contextmanager
    def running_fixture(self, driver, output, parent_exit=None, *, close_output=False):
        """make の代わりに、別セッションの孫を作る実 Python を起動する。"""
        real_popen, monotonic = subprocess.Popen, time.monotonic
        child_ids, child_descriptors, processes = [], [], []
        ready = self.root / (output.name + "-child")
        # 孫にも出力を継承させない場合は、孫の起動前に両方の記述子を閉じる。
        setup = "os.close(1)\nos.close(2)\n" if close_output else ""
        report = "" if close_output else "print('fixture ready',flush=True)\n"
        source = ("import os,pathlib,subprocess,sys,time\n"
                  f"{setup}"
                  "p=subprocess.Popen([sys.executable,'-c','import time; time.sleep(300)'], "
                  "start_new_session=True)\n"
                  "pathlib.Path(sys.argv[1]).write_text(str(p.pid))\n"
                  f"{report}"
                  + ("time.sleep(300)\n" if parent_exit is None else f"sys.exit({parent_exit})\n"))

        def launch(_command, **kwargs):
            if driver is SINGLE:
                self.make_tmp = Path(tempfile.mkdtemp(dir=kwargs["env"]["TMPDIR"]))
            process = real_popen([sys.executable, "-u", "-c", source, str(ready)], **kwargs)
            processes.append(process)
            deadline = monotonic() + 5
            while not ready.exists() and monotonic() < deadline:
                time.sleep(0.01)
            self.assertTrue(ready.exists(), "fixture の孫が起動しない")
            child_ids.append(int(ready.read_text()))
            child_descriptors.append(os.pidfd_open(child_ids[-1]))
            if parent_exit is not None:
                self.assertEqual(process.wait(timeout=5), parent_exit)
            return process

        namespace = driver["main"].__globals__
        with contextlib.ExitStack() as stack:
            if driver is SINGLE:
                stack.enter_context(mock.patch.dict(os.environ, TMPDIR=str(self.root)))
                stack.enter_context(mock.patch.object(sys, "argv", self.single_argv(output)))
            else:
                output.mkdir()
                args = types.SimpleNamespace(output_root=output, emacs=sys.executable,
                                             straight=self.root / "straight")
                stack.enter_context(mock.patch.dict(namespace, {
                    "arguments": lambda: args,
                    "prepare": lambda _: (self.root / "init", self.root / "project",
                                          self.root / "run.sh", {}),
                }))
            stack.enter_context(mock.patch("subprocess.Popen", side_effect=launch))
            try:
                yield namespace, processes, child_ids
            finally:
                # 回帰時にも fixture をテスト終了後へ残さない。
                for descriptor in child_descriptors:
                    try:
                        signal.pidfd_send_signal(descriptor, signal.SIGKILL)
                    except ProcessLookupError:
                        pass
                    finally:
                        os.close(descriptor)
                for process in processes:
                    process.kill()
                    process.wait(timeout=5)
                for pid in child_ids:
                    try:
                        os.waitpid(pid, 0)
                    except ChildProcessError:
                        pass

    def assert_stopped(self, processes, child_ids):
        self.assertEqual(len(processes), 1)
        self.assertIsNotNone(processes[0].poll(), "起動した親を回収していない")
        for pid in child_ids:
            deadline = time.monotonic() + 2
            while True:
                try:
                    state = Path(f"/proc/{pid}/stat").read_text().rsplit(")", 1)[1].split()[0]
                except FileNotFoundError:
                    break
                if time.monotonic() >= deadline:
                    self.fail("別セッションの孫が動作したまま残っている")
                time.sleep(0.01)

    def test_single_write_failure_and_interrupt_stop_descendants(self):
        for error in (OSError("fixture: write failed"), KeyboardInterrupt()):
            with self.subTest(error=type(error).__name__):
                output = self.root / type(error).__name__
                with self.running_fixture(SINGLE, output) as (_, processes, children):
                    real_open = Path.open

                    def open_log(path, *args, **kwargs):
                        opened = real_open(path, *args, **kwargs)
                        if path != output / "c-mode.log":
                            return opened
                        wrapper = mock.MagicMock(wraps=opened)
                        wrapper.__enter__.return_value = wrapper
                        wrapper.__exit__.side_effect = lambda *exc: opened.close()
                        wrapper.write.side_effect = error
                        return wrapper

                    with mock.patch.object(Path, "open", open_log):
                        with self.assertRaises(type(error)):
                            SINGLE["main"]()
                    self.assert_stopped(processes, children)

    def test_unavailable_cleanup_rejects_before_start(self):
        output = self.root / "unsupported"
        namespace = SINGLE["main"].__globals__
        with mock.patch.object(sys, "argv", self.single_argv(output)), \
             mock.patch.dict(namespace, {"process_cleanup_available": lambda: False}), \
             mock.patch("subprocess.Popen") as launch, contextlib.redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit) as error:
                SINGLE["main"]()
        self.assertEqual(error.exception.code, 2)
        launch.assert_not_called()
        self.assertFalse(output.exists())

    def test_single_timeout_stops_descendants(self):
        output = self.root / "timeout"
        with self.running_fixture(SINGLE, output) as (namespace, processes, children):
            ticks = itertools.chain([0], itertools.count(661))
            clock = types.SimpleNamespace(monotonic=lambda: next(ticks))
            with mock.patch.dict(namespace, {"time": clock}), contextlib.redirect_stdout(io.StringIO()):
                with self.assertRaises(SystemExit) as error:
                    SINGLE["main"]()
            self.assertNotEqual(error.exception.code, 0)
            self.assert_stopped(processes, children)
            self.assertFalse(self.make_tmp.exists())
            self.assertEqual(output.stat().st_mode & 0o077, 0)
            result = json.loads((output / "c-mode.json").read_text())
            self.assertTrue(result["outer_timeout"])
            self.assertFalse(result["valid_performance_measurement"])

    def test_single_timeout_after_pipe_eof_stops_descendants(self):
        """出力を閉じた親の終了待ちにも、起動からの残り時間を適用する。"""
        output = self.root / "closed-pipe"
        with self.running_fixture(SINGLE, output, close_output=True) as (namespace, processes, children):
            ticks = itertools.chain([0], itertools.repeat(659.9))
            clock = types.SimpleNamespace(monotonic=lambda: next(ticks))

            def watchdog(_signal, _frame):
                raise AssertionError("出力終了後も親を待っている")

            previous = signal.signal(signal.SIGALRM, watchdog)
            try:
                signal.setitimer(signal.ITIMER_REAL, 2)
                with mock.patch.dict(namespace, {"time": clock}), contextlib.redirect_stdout(io.StringIO()):
                    with self.assertRaises(SystemExit) as error:
                        SINGLE["main"]()
            finally:
                signal.setitimer(signal.ITIMER_REAL, 0)
                signal.signal(signal.SIGALRM, previous)
            self.assertNotEqual(error.exception.code, 0)
            self.assert_stopped(processes, children)
            result = json.loads((output / "c-mode.json").read_text())
            self.assertTrue(result["outer_timeout"])
            self.assertEqual(result["exit_status"], -signal.SIGKILL)
            self.assertFalse(result["valid_performance_measurement"])
            self.assertEqual(json.loads((output / "summary.json").read_text()), [result])

    def test_scope_preserves_existing_child_and_subreaper_setting(self):
        """開始前の子を巻き込まず、Linux の設定を元へ戻す。"""
        libc = ctypes.CDLL(None)
        before, after = ctypes.c_int(), ctypes.c_int()
        self.assertEqual(libc.prctl(37, ctypes.byref(before), 0, 0, 0), 0)
        with subprocess.Popen([sys.executable, "-c", "import time; time.sleep(30)"]) as existing:
            try:
                with SINGLE["ChildProcessScope"]() as scope:
                    owned = scope.start([sys.executable, "-c", "import time; time.sleep(30)"])
                self.assertIsNone(existing.poll())
                self.assertIsNotNone(owned.poll())
                self.assertEqual(libc.prctl(37, ctypes.byref(after), 0, 0, 0), 0)
                self.assertEqual(after.value, before.value)
            finally:
                existing.kill()

    def test_finished_parent_with_open_pipe_is_bounded_and_reaped(self):
        """親の先行終了後も、pipe 保持中の別セッションの孫を回収する。"""
        for code in (0, 7):
            with self.subTest(parent_exit=code):
                output = self.root / f"finished-{code}"
                with self.running_fixture(SINGLE, output, parent_exit=code) as (namespace, processes, children):
                    ticks = itertools.chain([0], itertools.count(661))
                    clock = types.SimpleNamespace(monotonic=lambda: next(ticks))

                    def watchdog(_signal, _frame):
                        raise AssertionError("上限後も終了済み親の pipe を待っている")

                    previous = signal.signal(signal.SIGALRM, watchdog)
                    try:
                        signal.setitimer(signal.ITIMER_REAL, 2)
                        with mock.patch.dict(namespace, {"time": clock}), contextlib.redirect_stdout(io.StringIO()):
                            with self.assertRaises(SystemExit) as error:
                                SINGLE["main"]()
                    finally:
                        signal.setitimer(signal.ITIMER_REAL, 0)
                        signal.signal(signal.SIGALRM, previous)
                    self.assertNotEqual(error.exception.code, 0)
                    self.assert_stopped(processes, children)
                    for pid in children:
                        with self.assertRaises(ChildProcessError):
                            os.waitpid(pid, os.WNOHANG)
                    result = json.loads((output / "c-mode.json").read_text())
                    self.assertTrue(result["outer_timeout"])
                    self.assertEqual(result["exit_status"], code)
                    self.assertFalse(result["valid_performance_measurement"])

    def test_lsp_finished_parent_reaps_descendants(self):
        for code in (0, 7):
            with self.subTest(parent_exit=code):
                output = self.root / f"lsp-finished-{code}"
                with self.running_fixture(LSP, output, parent_exit=code) as (_, processes, children):
                    with contextlib.redirect_stdout(io.StringIO()):
                        self.assertNotEqual(LSP["main"](), 0)
                    self.assert_stopped(processes, children)
                    for pid in children:
                        with self.assertRaises(ChildProcessError):
                            os.waitpid(pid, os.WNOHANG)

    def test_lsp_exception_and_interrupt_stop_descendants(self):
        for error in (OSError("fixture: sampling failed"), KeyboardInterrupt()):
            with self.subTest(error=type(error).__name__):
                output = self.root / ("lsp-" + type(error).__name__)
                with self.running_fixture(LSP, output) as (namespace, processes, children):
                    with mock.patch.dict(namespace, {"sample_processes": mock.Mock(side_effect=error)}):
                        with self.assertRaises(type(error)):
                            LSP["main"]()
                    self.assert_stopped(processes, children)


if __name__ == "__main__":
    unittest.main()
