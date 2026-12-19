"""負荷テストが起動したプロセスだけを終了・回収する。"""

import os
from pathlib import Path
import signal


def process_cleanup_available():
    """子の起動前に、Linux の列挙と pidfd の実利用可否を確認する。"""
    if not (Path("/proc/self/task").is_dir() and hasattr(os, "pidfd_open")
            and hasattr(signal, "pidfd_send_signal")):
        return False
    try:
        descriptor = os.pidfd_open(os.getpid())
        try:
            signal.pidfd_send_signal(descriptor, 0)
        finally:
            os.close(descriptor)
    except OSError:
        return False
    return True


def stop_process_tree(process):
    """別セッションへ分かれた timeout/script/Emacs も停止し、親を回収する。"""
    if process.poll() is not None:
        return
    pending, targets, seen = [process.pid], [], set()
    try:
        while pending:
            pid = pending.pop()
            if pid in seen:
                continue
            seen.add(pid)
            try:
                # PID の再利用で無関係なプロセスへ signal を送らない。
                descriptor = os.pidfd_open(pid)
            except ProcessLookupError:
                continue
            targets.append(descriptor)
            try:
                # 子孫を列挙する間に新しいプロセスを作らないよう停止する。
                signal.pidfd_send_signal(descriptor, signal.SIGSTOP)
                for task in Path(f"/proc/{pid}/task").iterdir():
                    pending.extend(int(child) for child in
                                   (task / "children").read_text().split())
            except (FileNotFoundError, ProcessLookupError):
                pass  # 子孫の終了と列挙が競合した場合。
    finally:
        for descriptor in reversed(targets):
            try:
                signal.pidfd_send_signal(descriptor, signal.SIGKILL)
            except ProcessLookupError:
                pass
            finally:
                os.close(descriptor)
        if process.poll() is None:
            process.kill()
        process.wait()
