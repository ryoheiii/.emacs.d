#!/usr/bin/env python3
"""隔離した実 Emacs/clangd で大規模 C の操作と資源量を再測定する。"""

import argparse
import json
import math
import os
from pathlib import Path
import resource
import re
import shutil
import subprocess
import sys
import time

from process_cleanup import ChildProcessScope, process_cleanup_available


def arguments():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--repo", required=True, type=Path)
    parser.add_argument("--straight", required=True, type=Path)
    parser.add_argument("--emacs", required=True)
    parser.add_argument("--output-root", required=True, type=Path)
    parser.add_argument("--lines", required=True, type=int)
    args = parser.parse_args()
    if not 100_000 <= args.lines <= 10_000_000:
        parser.error("--lines は 100000〜10000000 の整数が必要です")
    if sys.platform != "linux" or not Path("/proc").is_dir():
        parser.error("検証済みの対象は /proc を備えた Linux です")
    if not process_cleanup_available():
        parser.error("子プロセスを安全に停止できる Python 3.9 以上が必要です")
    args.repo = args.repo.resolve()
    args.straight = args.straight.resolve()
    if not (args.repo / "early-init.el").is_file():
        parser.error("--repo はこの設定リポジトリを指定してください")
    if args.straight.name != "straight" or not (
            args.straight / "repos/straight.el/bootstrap.el").is_file():
        parser.error("--straight は導入済みの専用 straight ディレクトリが必要です")
    args.emacs = shutil.which(args.emacs)
    if not args.emacs:
        parser.error("--emacs の実行ファイルが見つかりません")
    for tool in ("git", "clang", "clangd", "script", "timeout", "stty"):
        if not shutil.which(tool):
            parser.error(f"必要な実行ファイルがありません: {tool}")
    # 新規ディレクトリだけを許可し、既存の実験・ユーザーデータを上書きしない。
    if args.output_root.exists() or args.output_root.is_symlink():
        parser.error("--output-root は存在しないディレクトリを指定してください")
    args.output_root = args.output_root.resolve()
    if args.output_root == args.repo or args.repo in args.output_root.parents:
        parser.error("生成物の --output-root は作業ツリー外にしてください")
    return args


def prepare(args):
    case = args.output_root
    case.mkdir(mode=0o700, parents=True)
    init = case / "init"
    init.mkdir()
    subprocess.run(["git", "checkout-index", "--all", f"--prefix={init}/"],
                   cwd=args.repo, check=True)
    diff = subprocess.check_output(["git", "diff", "--binary"], cwd=args.repo)
    if diff:
        # 出力先の親に別のリポジトリがあっても、複製先を起点に差分を適用する。
        subprocess.run(["git", "--git-dir=.git", "apply", "--whitespace=nowarn"], cwd=init,
                       input=diff, check=True)
    straight = init / "loads/straight"
    if straight.is_symlink():
        straight.unlink()
    elif straight.exists():
        shutil.rmtree(straight)
    straight.symlink_to(args.straight)
    (init / "early-init.el").rename(init / "early-real.el")
    (init / "early-init.el").write_text(''';;; -*- lexical-binding: t; -*-
(setq native-comp-jit-compilation nil
      message-log-max t
      my-straight-base-dir-override (getenv "LSP_STRAIGHT_BASE"))
(defvar my-test--recorded-warnings nil)
(defun my-test--record-warning (type message &optional level &rest _)
  (push (list type message level) my-test--recorded-warnings))
(advice-add 'display-warning :before #'my-test--record-warning)
(load (expand-file-name "early-real.el" user-emacs-directory) nil t)
''')
    project = case / "project"
    project.mkdir()
    subprocess.run(["git", "init", "-q", str(project)], check=True)
    with (project / "large.c").open("w") as stream:
        stream.write("int remote_anchor(int);\nint fixture_item_19999(int);\n"
                     "int completion_probe(void) { return fixture_item_19999(1); }\n"
                     "int remote_probe(void) { return remote_anchor(1); }\n"
                     "static int fixture_helper(int n) { return n + 1; }\n")
        for i in range(20_000):
            stream.write(f"int fixture_item_{i:05d}(int n)\n{{\n"
                         "    /* deterministic fixture */\n"
                         f"    return fixture_helper(n) + {i};\n}}\n")
    for i in range(32):
        (project / f"part-{i:02d}.c").write_text("".join(
            f"int part_{i:02d}_value_{j:03d} = {j};\n" for j in range(128)))
    for i in range(max(0, math.ceil((args.lines - 104_101) / 5000))):
        (project / f"unit-{i:04d}.c").write_text("".join(
            f"int unit_{i:04d}_function_{j:04d}(int n)\n{{\n"
            f"    /* project scale fixture */\n    return n + {j};\n}}\n"
            for j in range(1000)))
    (project / "remote-provider.c").write_text(
        "int remote_anchor(int n) { return n + 1; }\n")
    (project / "remote-user.c").write_text(
        "int remote_anchor(int);\nint remote_user(void) { return remote_anchor(5); }\n")
    files = sorted(project.glob("*.c"))
    commands = [{"directory": str(project), "file": str(file),
                 "arguments": ["clang", "-std=c11", "-c", str(file)]} for file in files]
    (project / "compile_commands.json").write_text(json.dumps(commands))
    manifest = {"scale": args.lines, "files": len(files),
                "lines": sum(file.read_bytes().count(b"\n") for file in files),
                "bytes": sum(file.stat().st_size for file in files),
                "clangd_workers": 1, "memory_limit_kib": 6_291_456,
                "timeout_seconds": 300}
    (case / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
    shutil.copy2(Path(__file__).with_name("lsp-driver.el"), case / "lsp-driver.el")
    runner = case / "run.sh"
    runner.write_text('''#!/bin/sh
set -eu
stty cols 120 rows 40
exec "$LSP_EMACS" -nw --no-site-file --no-site-lisp --init-directory="$LSP_INIT" \
  -L "$LSP_INIT/tests" -l "$LSP_DRIVER"
''')
    runner.chmod(0o755)
    return init, project, runner, manifest


def sample_processes(root_pid, samples):
    queue = [root_pid]
    seen = set()
    while queue:
        pid = queue.pop()
        if pid in seen:
            continue
        seen.add(pid)
        try:
            directory = Path(f"/proc/{pid}")
            queue += [int(value) for value in
                      (directory / f"task/{pid}/children").read_text().split()]
            name = (directory / "comm").read_text().strip()
            if not name.startswith(("emacs", "clangd")):
                continue
            stat = (directory / "stat").read_text().rsplit(")", 1)[1].split()
            status = (directory / "status").read_text().splitlines()
            rss = max([int(line.split()[1]) for line in status
                       if line.startswith(("VmRSS:", "VmHWM:"))] or [0])
            cpu = (int(stat[11]) + int(stat[12])) / os.sysconf("SC_CLK_TCK")
            sample = samples.setdefault(pid, {"name": name, "max_rss_kib": 0,
                                               "cpu_seconds": 0})
            sample["max_rss_kib"] = max(sample["max_rss_kib"], rss)
            sample["cpu_seconds"] = max(sample["cpu_seconds"], cpu)
        except (FileNotFoundError, ProcessLookupError):
            pass  # 観測中に終了した短命の子プロセス。


def limits():
    resource.setrlimit(resource.RLIMIT_AS, (6 * 1024**3, 6 * 1024**3))


def main():
    args = arguments()
    init, project, runner, manifest = prepare(args)
    env = dict(os.environ, HOME=str(init), XDG_CACHE_HOME=str(init / "xdg-cache"),
               TERM="xterm-256color", LSP_INIT=str(init), LSP_PROJECT=str(project),
               LSP_RUNNER=str(runner), LSP_EMACS=args.emacs,
               LSP_DRIVER=str(args.output_root / "lsp-driver.el"),
               LSP_STRAIGHT_BASE=str(args.straight.parent) + "/")
    env.pop("DISPLAY", None)
    # 生成時間は含めず、起動〜終了を外部の単調時計で測る。
    started = time.monotonic()
    samples = {}
    with (args.output_root / "terminal.log").open("w") as log, ChildProcessScope() as scope:
        process = scope.start(
            ["timeout", "--kill-after=10", "300", "script", "-qec",
             'exec "$LSP_RUNNER"', "/dev/null"], stdout=log, stderr=subprocess.STDOUT,
            env=env, preexec_fn=limits, start_new_session=True)
        while process.poll() is None:
            sample_processes(process.pid, samples)
            time.sleep(0.1)
        code = process.wait()
    terminal = (args.output_root / "terminal.log").read_text(errors="replace")
    terminal = re.sub(r"\x1b\[[0-?]*[ -/]*[@-~]", "", terminal)
    completed = re.search(r"LSP_LIVE success nil cpu=[0-9.]+", terminal) is not None
    async_errors = re.findall(
        r"(?:[Ee]rror in (?:process sentinel|process filter|timer)|Error running"
        r"|An error occurred in diff-hl--update:)[^\r\n]*", terminal)
    warnings = re.findall(
        r"(?:Warning|Error|Emergency) \([^\r\n)]*\):[^\r\n]*", terminal)
    # 終了フックも含めて判定し、操作未完了や非同期失敗・警告を成功にしない。
    result_code = code if code else int(not completed or bool(async_errors or warnings))
    metrics = dict(manifest, exit_code=result_code, process_exit_code=code,
                   operations_completed=completed, async_errors=async_errors, warnings=warnings,
                   monotonic_seconds=time.monotonic() - started, processes=samples)
    (args.output_root / "metrics.json").write_text(json.dumps(metrics, indent=2) + "\n")
    print(json.dumps(metrics))
    return result_code


if __name__ == "__main__":
    sys.exit(main())
