#!/usr/bin/env python3
"""10 万行の実端末操作を隔離キャッシュで実行し、CPU と単調時計を保存する。"""

import argparse
import codecs
import json
import os
from pathlib import Path
import re
import resource
import selectors
import subprocess
import tempfile
import time

from process_cleanup import ChildProcessScope, process_cleanup_available

MODE_TIMEOUT_SECONDS = 660


def assess_log(text, exit_status, timed_out=False):
    """外側の終了状態と実端末ログから検証の成功可否を返す。"""
    text = re.sub(r"\x1b\[[0-?]*[ -/]*[@-~]", "", text)
    incomplete = "imenu-max-index-time" in text or "imenu-incomplete=t" in text
    max_rss, passed, completed = {}, set(), set()
    phase = None
    for line in text.splitlines():
        match = re.search(r"LARGE_FILE phase=(write|read)\b", line)
        if match:
            phase = match[1]
        match = re.search(r"LARGE_FILE phase=(write|read) max_rss_kib=(\d+)", line)
        if match:
            # この既存マーカーは、保存または全文 hash 照合の後にだけ出力される。
            max_rss[match[1]] = int(match[2])
        if phase in max_rss and re.search(
                r"\bpassed\s+1/1\s+my-test-large-file-live-edit-save-reopen\b", line):
            passed.add(phase)
        if phase in passed and "Ran 1 tests, 1 results as expected, 0 unexpected" in line:
            completed.add(phase)
    warnings_errors = [line.strip() for line in text.splitlines() if re.search(
        r"unexpected-warnings=|unexpected-async-errors=|Warning[ (:]|FAILED|"
        r"(?:Error|Emergency) \([^)]*\):|"
        r"runner-error=|imenu-incomplete=t|Error running|"
        r"[Ee]rror in (?:process sentinel|process filter|timer)|"
        r"An error occurred in diff-hl--update:", line)]
    missing = sorted({"write", "read"} - completed)
    valid = (exit_status == 0 and not timed_out and not incomplete
             and not warnings_errors and not missing)
    return {
        "imenu_incomplete_detected": incomplete,
        "completed_phases": sorted(completed), "missing_phase_completions": missing,
        "valid_performance_measurement": valid,
        "save_reopen_hash_verified": valid,
        "max_rss_kib": max_rss, "warnings_errors": warnings_errors,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--straight-dir", required=True, type=Path)
    parser.add_argument("--grammar-dir", type=Path)
    parser.add_argument("--output-dir", required=True, type=Path)
    parser.add_argument("--mode", choices=("c-mode", "c-ts-mode", "both"), default="both")
    args = parser.parse_args()
    if args.mode != "c-mode" and not args.grammar_dir:
        parser.error("c-ts-mode の検証には --grammar-dir が必要です")
    if not process_cleanup_available():
        parser.error("子プロセスを安全に停止できる Linux / Python 3.9 以上が必要です")
    work = Path(__file__).resolve().parents[2]
    output = args.output_dir.expanduser()
    if output.exists() or output.is_symlink():
        parser.error("--output-dir は存在しないディレクトリを指定してください")
    output = output.resolve()
    if output == work or work in output.parents:
        parser.error("生成物の --output-dir は作業ツリー外にしてください")
    output.mkdir(mode=0o700, parents=True)
    modes = ("c-mode", "c-ts-mode") if args.mode == "both" else (args.mode,)
    results = []

    def limits():
        resource.setrlimit(resource.RLIMIT_AS, (6 * 1024**3, 6 * 1024**3))

    for mode in modes:
        env = os.environ.copy()
        env.update(MY_LARGE_FILE_LINES="100000", MY_LARGE_FILE_LAYOUT="mixed",
                   MY_LARGE_FILE_EXPECT_MODE=mode)
        grammar = str(args.grammar_dir.resolve()) if mode == "c-ts-mode" else ""
        command = ["make", "test-tty-live",
                   "STRAIGHT_DIR=" + str(args.straight_dir.expanduser().resolve()),
                   "MY_TTY_LIVE_TEST=my-test-large-file-live.el",
                   "MY_TTY_LIVE_TIMEOUT=300", "TEST_TREESIT_DIR=" + grammar]
        log = output / (mode + ".log")
        started = time.monotonic()

        def remaining():
            """ログ読み取りと出力終了後のプロセス待機で、同じ制限時間を使う。"""
            seconds = MODE_TIMEOUT_SECONDS - (time.monotonic() - started)
            if seconds <= 0:
                raise subprocess.TimeoutExpired(command, MODE_TIMEOUT_SECONDS)
            return seconds

        decoder = codecs.getincrementaldecoder("utf-8")("replace")
        pending = ""
        starts, metrics = {}, {}
        timed_out = False
        # make の終了トラップが動かない強制終了時も、子孫を止めてから回収する。
        with log.open("wb") as raw, tempfile.TemporaryDirectory() as tmp, ChildProcessScope() as scope:
            env["TMPDIR"] = tmp
            process = scope.start(command, cwd=work, env=env, stdout=subprocess.PIPE,
                                  stderr=subprocess.STDOUT, start_new_session=True,
                                  preexec_fn=limits)
            try:
                with selectors.DefaultSelector() as selector:
                    selector.register(process.stdout, selectors.EVENT_READ)
                    while selector.get_map():
                        for key, _ in selector.select(min(1, remaining())):
                            chunk = os.read(key.fd, 65536)
                            if not chunk:
                                selector.unregister(key.fileobj)
                                continue
                            raw.write(chunk)
                            raw.flush()
                            pending += decoder.decode(chunk)
                            while "\n" in pending:
                                line, pending = pending.split("\n", 1)
                                observed = time.monotonic()
                                match = re.search(r"LARGE_FILE phase=(write|read) start=(\S+)", line)
                                if match:
                                    starts[match.groups()] = observed
                                match = re.search(
                                    r"LARGE_FILE phase=(write|read) metric=(\S+) "
                                    r"cpu_seconds=([\d.]+) imenu_requests=(\d+) "
                                    r"imenu_cpu_seconds=([\d.]+) idle_at_start=([-\d.]+)", line)
                                if match:
                                    phase, label, cpu, requests, imenu_cpu, idle = match.groups()
                                    metrics.setdefault(phase, {})[label] = {
                                        "cpu_seconds": float(cpu),
                                        "monotonic_seconds": round(
                                            observed - starts[(phase, label)], 6),
                                        "imenu_requests": int(requests),
                                        "imenu_cpu_seconds": float(imenu_cpu),
                                        "idle_at_start": float(idle),
                                    }
                code = process.wait(timeout=remaining())
            except subprocess.TimeoutExpired:
                timed_out = True
                scope.stop()
                code = process.returncode
            finally:
                process.stdout.close()
        text = re.sub(r"\x1b\[[0-?]*[ -/]*[@-~]", "", log.read_text(errors="replace"))
        assessment = assess_log(text, code, timed_out)
        record = {
            "mode": mode, "source_lines": 100000, "layout": "mixed",
            "exit_status": code, "outer_timeout": timed_out,
            "monotonic_seconds": round(time.monotonic() - started, 6),
            "address_space_limit_bytes": 6 * 1024**3,
            "emacs_timeout_seconds": 300, "metrics": metrics,
            **assessment,
        }
        (output / (mode + ".json")).write_text(json.dumps(record, ensure_ascii=False, indent=2) + "\n")
        results.append(record)
        (output / "summary.json").write_text(json.dumps(results, ensure_ascii=False, indent=2) + "\n")
        print(json.dumps({"mode": mode, "exit_status": code,
                          "valid_performance_measurement": record["valid_performance_measurement"],
                          "monotonic_seconds": record["monotonic_seconds"]}), flush=True)
        if not record["valid_performance_measurement"]:
            raise SystemExit(code or 1)


if __name__ == "__main__":
    main()
