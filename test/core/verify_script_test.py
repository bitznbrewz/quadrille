"""Regression tests for scripts/verify.sh exit codes, retry logic, and CLI validation."""

import os
from pathlib import Path
import signal
import stat
import subprocess
import sys
import tempfile
import time
import unittest

VERIFY_SH = (
    Path(sys.argv[1]).resolve()
    if len(sys.argv) > 1
    else Path(__file__).resolve().parents[2] / "scripts" / "verify.sh"
)


def make_executable(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(content, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR)


class VerifyScriptTest(unittest.TestCase):
    def run_verify(
        self,
        args: list[str],
        *,
        opam_script: str,
        npm_script: str = "#!/usr/bin/env bash\nexit 0\n",
    ) -> tuple[subprocess.CompletedProcess[str], Path]:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)

        # Recreate minimal repo layout around scripts/verify.sh
        script_dst = root / "scripts" / "verify.sh"
        make_executable(script_dst, VERIFY_SH.read_text(encoding="utf-8"))
        make_executable(root / "tools" / "check_repo_invariants.py", "print('ok')\n")
        make_executable(
            root / "_build" / "default" / "test" / "table_server" / "gen_wire_fixtures.exe",
            "#!/usr/bin/env bash\nexit 0\n",
        )
        (root / "web" / "node_modules").mkdir(parents=True, exist_ok=True)

        fake_bin = root / "fake_bin"
        make_executable(fake_bin / "opam", opam_script)
        make_executable(fake_bin / "npm", npm_script)

        env = os.environ.copy()
        env["PATH"] = f"{fake_bin}:{env.get('PATH', '')}"
        env["VERIFY_DUNE_RETRY_SLEEP"] = "0"
        env["CALL_LOG"] = str(root / "calls.log")
        env["NPM_CALL_LOG"] = str(root / "npm_calls.log")
        work_tmp = root / "tmp_work"
        work_tmp.mkdir(parents=True, exist_ok=True)
        env["TMPDIR"] = str(work_tmp)

        proc = subprocess.run(
            ["bash", str(script_dst), *args],
            cwd=root,
            env=env,
            text=True,
            capture_output=True,
            check=False,
        )
        return proc, root

    def test_ordinary_dune_failure_exits_nonzero_without_retrying(self):
        for msg in (
            "FAIL: blocker test failed (deadlock check)",
            "FAIL: timed out waiting for lock on test database",
            "Error: permission denied: _build/.lock",
            'FAIL: expected "Another instance of dune is already running"',
            'FAIL: expected "A running dune (pid: 99) instance has locked the build directory"',
        ):
            with self.subTest(msg=msg):
                opam = f"""#!/usr/bin/env bash
echo "$*" >> "$CALL_LOG"
if [[ "$*" == *"runtest"* ]]; then
  echo {msg!r} >&2
  exit 1
fi
exit 0
"""
                proc, root = self.run_verify(["--quick"], opam_script=opam)
                self.assertNotEqual(proc.returncode, 0)
                calls = (root / "calls.log").read_text(encoding="utf-8").splitlines()
                runtest_calls = [c for c in calls if "runtest" in c]
                self.assertEqual(len(runtest_calls), 1)
                self.assertIn(msg, proc.stdout + proc.stderr)

    def test_build_step_dune_failure_exits_nonzero(self):
        opam = """#!/usr/bin/env bash
echo "$*" >> "$CALL_LOG"
echo "File foo.ml, line 1: Syntax error" >&2
exit 1
"""
        proc, root = self.run_verify(["--quick"], opam_script=opam)
        self.assertNotEqual(proc.returncode, 0)
        calls = (root / "calls.log").read_text(encoding="utf-8").splitlines()
        self.assertEqual(len(calls), 1)

    def test_dune_lock_contention_retries_and_succeeds(self):
        opam = """#!/usr/bin/env bash
echo "$*" >> "$CALL_LOG"
count=$(wc -l < "$CALL_LOG" | tr -d ' ')
if [[ "$count" -lt 3 ]]; then
  echo "Error: A running dune (pid: 12345) instance has locked the build directory." >&2
  exit 1
fi
exit 0
"""
        proc, root = self.run_verify(["--quick"], opam_script=opam)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        calls = (root / "calls.log").read_text(encoding="utf-8").splitlines()
        # 2 retries + 1 success for build, then 1 runtest
        self.assertEqual(len(calls), 4)

    def test_dune_lock_contention_exhausted_exits_nonzero(self):
        opam = """#!/usr/bin/env bash
echo "$*" >> "$CALL_LOG"
echo "Error: Server returned error: Build requests require a watch-mode server." >&2
exit 1
"""
        proc, root = self.run_verify(["--quick"], opam_script=opam)
        self.assertNotEqual(proc.returncode, 0)
        calls = (root / "calls.log").read_text(encoding="utf-8").splitlines()
        self.assertEqual(len(calls), 5)

    def test_invalid_pkg_values_rejected_before_running_checks(self):
        opam = "#!/usr/bin/env bash\necho \"$*\" >> \"$CALL_LOG\"\nexit 0\n"
        for bad in ("../lib", "nonexistent", "--quick", "rules/boundaries"):
            with self.subTest(bad=bad):
                proc, root = self.run_verify(["--pkg", bad], opam_script=opam)
                self.assertEqual(proc.returncode, 2)
                self.assertFalse((root / "calls.log").exists())

    def test_quick_combined_with_pkg_retains_boundaries(self):
        opam = "#!/usr/bin/env bash\necho \"$*\" >> \"$CALL_LOG\"\nexit 0\n"
        proc, root = self.run_verify(["--quick", "--pkg", "pod"], opam_script=opam)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        calls = (root / "calls.log").read_text(encoding="utf-8").splitlines()
        runtest_calls = [c for c in calls if "runtest" in c]
        self.assertEqual(len(runtest_calls), 1)
        self.assertIn("test/pod", runtest_calls[0])
        self.assertIn("test/rules/boundaries", runtest_calls[0])

    def test_web_failures_and_bundle_selection(self):
        opam = "#!/usr/bin/env bash\nexit 0\n"
        for failing_cmd, args in (
            ("run typecheck", ["--quick"]),
            ("test", ["--quick"]),
            ("run build:bundle", []),
        ):
            with self.subTest(failing_cmd=failing_cmd):
                npm = f"""#!/usr/bin/env bash
echo "$*" >> "$NPM_CALL_LOG"
if [[ "$*" == "{failing_cmd}" ]]; then
  echo "web fail: {failing_cmd}" >&2
  exit 1
fi
exit 0
"""
                proc, _ = self.run_verify(args, opam_script=opam, npm_script=npm)
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn(f"web fail: {failing_cmd}", proc.stdout + proc.stderr)

        npm_log = '#!/usr/bin/env bash\necho "$*" >> "$NPM_CALL_LOG"\nexit 0\n'
        for args, expect_bundle in (
            ([], True),
            (["--quick"], False),
            (["--pkg", "core"], False),
        ):
            with self.subTest(args=args):
                proc, root = self.run_verify(args, opam_script=opam, npm_script=npm_log)
                self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
                npm_calls = (root / "npm_calls.log").read_text(encoding="utf-8").splitlines()
                self.assertIn("run typecheck", npm_calls)
                self.assertIn("test", npm_calls)
                self.assertEqual("run build:bundle" in npm_calls, expect_bundle)

    def test_sigterm_terminates_grandchild_and_cleans_tempdir(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        script_dst = root / "scripts" / "verify.sh"
        make_executable(script_dst, VERIFY_SH.read_text(encoding="utf-8"))
        make_executable(root / "tools" / "check_repo_invariants.py", "print('ok')\n")
        make_executable(
            root / "_build" / "default" / "test" / "table_server" / "gen_wire_fixtures.exe",
            "#!/usr/bin/env bash\nexit 0\n",
        )
        (root / "web" / "node_modules").mkdir(parents=True, exist_ok=True)
        work_tmp = root / "tmp_work"
        work_tmp.mkdir(parents=True, exist_ok=True)
        pid_file = root / "grandchild.pid"

        fake_bin = root / "fake_bin"
        make_executable(
            fake_bin / "opam",
            f"""#!/usr/bin/env bash
if [[ "$*" == *"runtest"* ]]; then
  bash -c 'sleep 30 & echo $! > "{pid_file}"; wait'
  exit 0
fi
exit 0
""",
        )
        make_executable(fake_bin / "npm", "#!/usr/bin/env bash\nexit 0\n")

        env = os.environ.copy()
        env["PATH"] = f"{fake_bin}:{env.get('PATH', '')}"
        env["TMPDIR"] = str(work_tmp)

        proc = subprocess.Popen(
            ["bash", str(script_dst), "--quick"],
            cwd=root,
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        grandchild_pid: int | None = None
        grandchild_reaped = False
        try:
            deadline = time.monotonic() + 5.0
            while not pid_file.exists() or not pid_file.read_text(encoding="utf-8").strip():
                self.assertLess(time.monotonic(), deadline, "grandchild did not start")
                time.sleep(0.05)
            grandchild_pid = int(pid_file.read_text(encoding="utf-8").strip())
            proc.send_signal(signal.SIGTERM)
            proc.communicate(timeout=5)
            self.assertEqual(proc.returncode, 143)
            self.assertEqual(list(work_tmp.iterdir()), [])
            # Wait briefly for kernel to reap terminated grandchild
            deadline = time.monotonic() + 2.0
            alive = True
            while time.monotonic() < deadline:
                try:
                    os.kill(grandchild_pid, 0)
                except ProcessLookupError:
                    alive = False
                    grandchild_reaped = True
                    grandchild_pid = None
                    break
                time.sleep(0.05)
            self.assertFalse(alive, f"grandchild PID {grandchild_pid} survived SIGTERM")
        finally:
            if proc.poll() is None:
                proc.kill()
                proc.wait()
            if not grandchild_reaped:
                if grandchild_pid is None and pid_file.exists():
                    raw_pid = pid_file.read_text(encoding="utf-8").strip()
                    if raw_pid.isdigit():
                        grandchild_pid = int(raw_pid)
                if grandchild_pid is not None:
                    try:
                        os.kill(grandchild_pid, signal.SIGKILL)
                    except ProcessLookupError:
                        pass


if __name__ == "__main__":
    unittest.main(argv=[sys.argv[0]])
