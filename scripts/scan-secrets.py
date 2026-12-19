#!/usr/bin/env python3
"""Local, fail-closed Gitleaks gate. Never print matched text or write a report."""

import argparse
import json
from pathlib import Path
import subprocess
import sys


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    scope = parser.add_mutually_exclusive_group(required=True)
    scope.add_argument("--staged", action="store_true", help="check the staged diff before committing")
    scope.add_argument("--history", action="store_true", help="scan all locally available Git refs")
    args = parser.parse_args()
    flags = ["--pre-commit", "--staged"] if args.staged else ["--log-opts=--all"]
    try:
        scan = subprocess.run(
            ["gitleaks", "git", *flags, "--redact=100", "--no-banner", "--no-color",
             "--report-format=json", "--report-path=-", "--exit-code=10", "."],
            cwd=Path(__file__).resolve().parents[1], capture_output=True,
        )
    except FileNotFoundError:
        print("Install Gitleaks (brew install gitleaks) and retry.", file=sys.stderr)
        return 2
    if scan.returncode == 0:
        print(f"Gitleaks found no secrets in {'the staged diff' if args.staged else 'local Git history'}.")
        return 0
    if scan.returncode != 10:
        print("Gitleaks failed. Check the Git checkout and Gitleaks version.", file=sys.stderr)
        return 2
    # Even a redacted verbose finding can include unrelated secrets on the same
    # line. Only show the location and rule, never context or commit messages.
    print("Potential secrets detected. Remove them before committing.", file=sys.stderr)
    for item in json.loads(scan.stdout):
        print(f"{item['File']!r}:{item['StartLine']} ({item['RuleID']})", file=sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main())
