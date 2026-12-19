"""単一スレッドの負荷ドライバーが起動する子孫を、1 実行の範囲で回収する。"""

import ctypes
import os
from pathlib import Path
import signal
import subprocess


_LIBC = ctypes.CDLL(None, use_errno=True)
_PR_SET_CHILD_SUBREAPER = 36
_PR_GET_CHILD_SUBREAPER = 37


def _subreaper(value=None):
    """Linux の孤児引受け設定を取得、または変更する。"""
    current = ctypes.c_int()
    result = (_LIBC.prctl(_PR_GET_CHILD_SUBREAPER, ctypes.byref(current), 0, 0, 0) if value is None
              else _LIBC.prctl(_PR_SET_CHILD_SUBREAPER, value, 0, 0, 0))
    if result < 0:
        error = ctypes.get_errno()
        raise OSError(error, os.strerror(error))
    return current.value if value is None else value


def _children(pid):
    """PID の全スレッドから直接の子 PID を集める。"""
    children = set()
    try:
        for task in Path(f"/proc/{pid}/task").iterdir():
            try:
                children.update(int(child) for child in
                                (task / "children").read_text().split())
            except FileNotFoundError:
                pass
    except FileNotFoundError:
        pass
    return children


def process_cleanup_available():
    """子の起動前に pidfd と subreaper の実利用可否を確認する。"""
    if not (Path("/proc/self/task").is_dir() and hasattr(os, "pidfd_open")
            and hasattr(signal, "pidfd_send_signal")):
        return False
    try:
        _subreaper(_subreaper())
        descriptor = os.pidfd_open(os.getpid())
        try:
            signal.pidfd_send_signal(descriptor, 0)
        finally:
            os.close(descriptor)
    except OSError:
        return False
    return True


def _kill_trees(pids):
    """別セッションに分かれた子孫も pidfd で停止する。"""
    pending, targets, seen = list(pids), [], set()
    try:
        while pending:
            pid = pending.pop()
            if pid in seen:
                continue
            seen.add(pid)
            try:
                descriptor = os.pidfd_open(pid)
            except ProcessLookupError:
                continue
            targets.append(descriptor)
            try:
                signal.pidfd_send_signal(descriptor, signal.SIGSTOP)
                pending.extend(_children(pid))
            except ProcessLookupError:
                pass
    finally:
        for descriptor in reversed(targets):
            try:
                signal.pidfd_send_signal(descriptor, signal.SIGKILL)
            except ProcessLookupError:
                pass
            finally:
                os.close(descriptor)


class ChildProcessScope:
    """起動前から孤児を引き受け、終了時に子孫と設定を後始末する。

    この範囲で起動するのは 1 個のドライバーだけとする。開始前から存在する
    子プロセスは対象に含めず、他のスレッドから同時に子を起動しない。
    """

    def __enter__(self):
        self.existing = _children(os.getpid())
        self.previous = _subreaper()
        self.process = None
        _subreaper(1)
        return self

    def start(self, *args, **kwargs):
        self.process = subprocess.Popen(*args, **kwargs)
        return self.process

    def stop(self):
        # 親が最初の観測前に終了しても、Kernel がこのプロセスへ子を引き渡す。
        # 停止中の再親子化もあるため、引き受けた子がなくなるまで回収する。
        while children := _children(os.getpid()) - self.existing:
            _kill_trees(children)
            if self.process is not None:
                self.process.wait()
            for pid in children:
                try:
                    os.waitpid(pid, 0)
                except ChildProcessError:
                    pass  # Popen.wait 済み、または停止中に親子関係が変わった。
        if self.process is not None:
            self.process.wait()

    def __exit__(self, *_):
        try:
            self.stop()
        finally:
            _subreaper(self.previous)
