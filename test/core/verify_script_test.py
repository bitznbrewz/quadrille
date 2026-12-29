"""Regression tests for scripts/verify.sh exit codes, retry logic, and CLI validation."""

import os
from pathlib import Path
import stat
import subprocess
import sys
import tempfile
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
        opam = """#!/usr/bin/env bash
echo "$*" >> "$CALL_LOG"
if [[ "$*" == *"runtest"* ]]; then
  echo "FAIL: blocker test failed (deadlock check)" >&2
  exit 1
fi
exit 0
"""
        proc, root = self.run_verify(["--quick"], opam_script=opam)
        self.assertNotEqual(proc.returncode, 0)
        calls = (root / "calls.log").read_text(encoding="utf-8").splitlines()
        runtest_calls = [c for c in calls if "runtest" in c]
        self.assertEqual(len(runtest_calls), 1)
        self.assertIn("blocker test failed", proc.stdout + proc.stderr)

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


if __name__ == "__main__":
    unittest.main(argv=[sys.argv[0]])
