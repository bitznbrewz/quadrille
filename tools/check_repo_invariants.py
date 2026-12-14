#!/usr/bin/env python3
"""Deterministic static-analysis and architectural boundary linter for Quadrille.

Enforces invariants that the OCaml / TypeScript compilers alone do not check:
  A. No unordered Hashtbl iteration in pure/deterministic simulation libraries
  B. No ambient Random.* or wall-clock Time*.now / gettimeofday in pure simulation libs
  C. Explicit .mli boundary files for every library module (with frozen legacy allowlist)
  D. Frozen Core_engine reference containment (prevent new usages before Phase 2 removal)
"""

from __future__ import annotations

import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent

DETERMINISTIC_LIB_DIRS = [
    ROOT / "lib" / "core",
    ROOT / "lib" / "protocol",
    ROOT / "lib" / "rules_engine",
    ROOT / "lib" / "goldfish",
    ROOT / "lib" / "table",
]

HASHTBL_ITER_RE = re.compile(
    r"\b(?:Hashtbl(?:\.Poly)?|Table)\."
    r"(iter|iteri|iter_keys|iter_vals|fold|to_alist|data|keys|choose|choose_exn)\b"
)
SORT_RE = re.compile(r"\b(List\.sort|Set\.of_list|Map\.of_alist)\b")

AMBIENT_NONDET_PATTERNS = [
    ("Random.", re.compile(r"(?<![A-Za-z0-9_])Random\.")),
    ("Unix.gettimeofday", re.compile(r"\bUnix\.gettimeofday\b")),
    ("Unix.time", re.compile(r"\bUnix\.time\b")),
    ("Core_unix.gettimeofday", re.compile(r"\bCore_unix\.gettimeofday\b")),
    ("Core_unix.time", re.compile(r"\bCore_unix\.time\b")),
    ("Time_ns.now", re.compile(r"\bTime_ns\.now\b")),
    ("Time_float.now", re.compile(r"\bTime_float\.now\b")),
    ("Time_float_unix.now", re.compile(r"\bTime_float_unix\.now\b")),
    ("Time_ns_unix.now", re.compile(r"\bTime_ns_unix\.now\b")),
]

MISSING_MLI_ALLOWLIST: set[str] = set()

CORE_ENGINE_ALLOWLIST: set[str] = set()

CORE_ENGINE_RE = re.compile(r"\bCore_engine\b")


def rel(path: pathlib.Path) -> str:
    return path.relative_to(ROOT).as_posix()


OCAML_IDENT_CHAR_RE = re.compile(r"[A-Za-z0-9_']")
OCAML_QUOTED_STRING_OPEN_RE = re.compile(r"\{([a-z_]*)\|")
OCAML_CHAR_LITERAL_RE = re.compile(
    r"'(?:\\(?:[\\'\"ntbr ]|[0-9]{3}|x[0-9A-Fa-f]{2}|o[0-7]{3})|[^\\'\n])'"
)


def _blank_slice(text: str, start: int, end: int) -> str:
    return "".join("\n" if ch == "\n" else " " for ch in text[start:end])


def _consume_ocaml_string(text: str, start: int) -> int:
    """Consume an OCaml double-quoted string starting at `start` (pointing at `"`)."""
    n = len(text)
    i = start + 1
    while i < n:
        ch = text[i]
        if ch == "\\" and i + 1 < n:
            i += 2
        elif ch == '"':
            return i + 1
        else:
            i += 1
    return n


def _consume_ocaml_quoted_string(text: str, start: int) -> int | None:
    """If `start` begins `{delim|...|delim}`, return index after closing `|delim}`."""
    m = OCAML_QUOTED_STRING_OPEN_RE.match(text, start)
    if m is None:
        return None
    delim = m.group(1)
    end_marker = f"|{delim}}}"
    end_pos = text.find(end_marker, m.end())
    if end_pos == -1:
        return len(text)
    return end_pos + len(end_marker)


def _consume_ocaml_char_literal(text: str, start: int) -> int | None:
    """If `start` begins a char literal (not preceded by identifier/type-var char), return end index."""
    if start > 0 and OCAML_IDENT_CHAR_RE.match(text[start - 1]):
        return None
    m = OCAML_CHAR_LITERAL_RE.match(text, start)
    if m is None:
        return None
    return m.end()


def strip_ocaml_comments_and_strings(text: str) -> str:
    """Replace OCaml string literals, quoted strings, char literals, and nested (* ... *)
    comments with spaces (preserving newlines)."""
    out: list[str] = []
    i = 0
    n = len(text)
    comment_depth = 0
    while i < n:
        ch = text[i]
        nxt = text[i + 1] if i + 1 < n else ""
        if comment_depth > 0:
            if ch == "(" and nxt == "*":
                comment_depth += 1
                out.append("  ")
                i += 2
            elif ch == "*" and nxt == ")":
                comment_depth -= 1
                out.append("  ")
                i += 2
            elif ch == '"':
                end = _consume_ocaml_string(text, i)
                out.append(_blank_slice(text, i, end))
                i = end
            elif ch == "{":
                end = _consume_ocaml_quoted_string(text, i)
                if end is not None:
                    out.append(_blank_slice(text, i, end))
                    i = end
                else:
                    out.append(" ")
                    i += 1
            elif ch == "'":
                end = _consume_ocaml_char_literal(text, i)
                if end is not None:
                    out.append(_blank_slice(text, i, end))
                    i = end
                else:
                    out.append(" ")
                    i += 1
            else:
                out.append("\n" if ch == "\n" else " ")
                i += 1
        else:
            if ch == "(" and nxt == "*":
                comment_depth = 1
                out.append("  ")
                i += 2
            elif ch == '"':
                end = _consume_ocaml_string(text, i)
                out.append(_blank_slice(text, i, end))
                i = end
            elif ch == "{":
                end = _consume_ocaml_quoted_string(text, i)
                if end is not None:
                    out.append(_blank_slice(text, i, end))
                    i = end
                else:
                    out.append(ch)
                    i += 1
            elif ch == "'":
                end = _consume_ocaml_char_literal(text, i)
                if end is not None:
                    out.append(_blank_slice(text, i, end))
                    i = end
                else:
                    out.append(ch)
                    i += 1
            else:
                out.append(ch)
                i += 1
    return "".join(out)


def run_lexer_self_tests() -> None:
    """Verify strip_ocaml_comments_and_strings stays in sync on tricky OCaml syntax."""
    # 1. Char literal containing double quote must not flip string state.
    s1 = """let q = '"' in Hashtbl.iter tbl ~f:ignore"""
    out1 = strip_ocaml_comments_and_strings(s1)
    assert HASHTBL_ITER_RE.search(out1), f"lost sync on char quote: {out1!r}"

    # 2. Quoted raw string containing unclosed quote and comment opener.
    s2 = """let s = {| "unclosed (* |} in Random.int 5"""
    out2 = strip_ocaml_comments_and_strings(s2)
    assert "Random.int" in out2, f"lost sync on quoted raw string: {out2!r}"

    # 3. Comment containing string with '*)' plus char quote plus quoted raw string.
    s3 = """(* "*)" '"' {| "|} *) Hashtbl.iter tbl ~f:ignore"""
    out3 = strip_ocaml_comments_and_strings(s3)
    assert HASHTBL_ITER_RE.search(out3), f"lost sync on comment with strings/chars: {out3!r}"

    # 4. Custom-delimited raw string containing '|}' and nested comment opener.
    s4 = """let r = {sql| "|} (* |sql} in Table.fold tbl ~init:0 ~f:ignore"""
    out4 = strip_ocaml_comments_and_strings(s4)
    assert HASHTBL_ITER_RE.search(out4), f"lost sync on custom raw string: {out4!r}"

    # 5. Escaped char literals ('\'', '\\', '\n', '\123', '\x22', '\o042', 'a') + type vars/primes.
    s5 = (
        r"""let f (x' : 'a) = (x', '\'', '\\', '\n', '\123', '\x22', '\o042', 'a') """
        """in Hashtbl.Poly.to_alist tbl"""
    )
    out5 = strip_ocaml_comments_and_strings(s5)
    assert HASHTBL_ITER_RE.search(out5), f"lost sync on escaped chars / type vars: {out5!r}"
    assert "x'" in out5 and "'a" in out5, f"clobbered identifier/type var: {out5!r}"

    # 6. Nested comments containing raw strings and string literals hide interior code, preserve newlines.
    s6 = '(* outer\n  (* inner "*)" {raw| *) |raw} *)\n  Hashtbl.iter tbl\n*)\nHashtbl.choose tbl'
    out6 = strip_ocaml_comments_and_strings(s6)
    lines6 = out6.splitlines()
    assert len(lines6) == 5, f"line count changed: {lines6!r}"
    assert not HASHTBL_ITER_RE.search("\n".join(lines6[:4])), f"leaked commented code: {out6!r}"
    assert HASHTBL_ITER_RE.search(lines6[4]), f"stripped code after nested comment: {out6!r}"


def check_hashtbl_determinism(violations: list[str]) -> None:
    for lib_dir in DETERMINISTIC_LIB_DIRS:
        for path in sorted(lib_dir.rglob("*.ml")):
            raw_lines = path.read_text(encoding="utf-8").splitlines()
            code_lines = strip_ocaml_comments_and_strings(
                "\n".join(raw_lines)
            ).splitlines()
            for idx, line in enumerate(code_lines):
                if HASHTBL_ITER_RE.search(line):
                    prev_ctx = "\n".join(raw_lines[max(0, idx - 2) : idx + 1])
                    next_ctx = "\n".join(
                        code_lines[idx : min(len(code_lines), idx + 4)]
                    )
                    if "@deterministic-order-ok" in prev_ctx:
                        continue
                    if SORT_RE.search(next_ctx):
                        continue
                    violations.append(
                        f"[A: Hashtbl order] {rel(path)}:{idx + 1}: unordered Hashtbl iteration "
                        f"in deterministic library; sort keys/results or annotate "
                        f"(* @deterministic-order-ok: <reason> *)"
                    )


def check_ambient_nondeterminism(violations: list[str]) -> None:
    for lib_dir in DETERMINISTIC_LIB_DIRS:
        for path in sorted(lib_dir.rglob("*.ml")):
            code_lines = strip_ocaml_comments_and_strings(
                path.read_text(encoding="utf-8")
            ).splitlines()
            for idx, line in enumerate(code_lines):
                for label, pattern in AMBIENT_NONDET_PATTERNS:
                    if pattern.search(line):
                        violations.append(
                            f"[B: Ambient nondeterminism] {rel(path)}:{idx + 1}: "
                            f"forbidden `{label}` in deterministic simulation library "
                            f"(use Splittable_random or explicit state)"
                        )


def check_mli_boundaries(violations: list[str]) -> None:
    seen_allowlisted: set[str] = set()
    for path in sorted((ROOT / "lib").rglob("*.ml")):
        r = rel(path)
        mli = path.with_suffix(".mli")
        if mli.exists():
            if r in MISSING_MLI_ALLOWLIST:
                violations.append(
                    f"[C: Stale allowlist] {r} now has an .mli file; "
                    f"remove it from MISSING_MLI_ALLOWLIST in tools/check_repo_invariants.py"
                )
        else:
            if r in MISSING_MLI_ALLOWLIST:
                seen_allowlisted.add(r)
            else:
                violations.append(
                    f"[C: Missing .mli] {r}: every library module under lib/*/ must expose an explicit .mli interface"
                )
    for missing in sorted(MISSING_MLI_ALLOWLIST - seen_allowlisted):
        violations.append(
            f"[C: Stale allowlist] {missing} no longer exists; update MISSING_MLI_ALLOWLIST"
        )


def check_core_engine_freeze(violations: list[str]) -> None:
    scan_roots = [ROOT / "lib", ROOT / "bin", ROOT / "test", ROOT / "web" / "src"]
    exts = {".ml", ".mli", ".ts", ".tsx"}
    seen_allowlisted: set[str] = set()
    for scan_root in scan_roots:
        for path in sorted(scan_root.rglob("*")):
            if not path.is_file() or path.suffix not in exts:
                continue
            r = rel(path)
            text = path.read_text(encoding="utf-8")
            matches = [
                idx + 1
                for idx, line in enumerate(text.splitlines())
                if CORE_ENGINE_RE.search(line)
            ]
            is_core_engine_file = path.stem.lower() == "core_engine"
            if matches or is_core_engine_file:
                if r in CORE_ENGINE_ALLOWLIST:
                    seen_allowlisted.add(r)
                elif matches:
                    violations.append(
                        f"[D: Core_engine frozen] {r}:{matches[0]}: new reference to legacy Core_engine "
                        f"(use Cr_engine; Core_engine is scheduled for removal)"
                    )
                else:
                    violations.append(
                        f"[D: Core_engine frozen] {r}:1: new Core_engine module file "
                        f"(use Cr_engine; Core_engine is scheduled for removal)"
                    )
    for stale in sorted(CORE_ENGINE_ALLOWLIST - seen_allowlisted):
        violations.append(
            f"[D: Stale allowlist] {stale} no longer references Core_engine; "
            f"remove it from CORE_ENGINE_ALLOWLIST in tools/check_repo_invariants.py"
        )


def main(argv: list[str] | None = None) -> int:
    args = sys.argv[1:] if argv is None else argv
    run_lexer_self_tests()
    if args == ["--self-test"]:
        print("OCaml lexer self-tests PASSED.")
        return 0
    if args:
        print(f"Usage: {sys.argv[0]} [--self-test]", file=sys.stderr)
        return 2

    violations: list[str] = []
    check_hashtbl_determinism(violations)
    check_ambient_nondeterminism(violations)
    check_mli_boundaries(violations)
    check_core_engine_freeze(violations)

    if violations:
        print("Repository invariant check FAILED:", file=sys.stderr)
        for v in violations:
            print(f"  - {v}", file=sys.stderr)
        return 1

    print(
        "Repository invariant check PASSED: "
        "OCaml lexer self-tests, Hashtbl determinism (A), zero ambient clock/RNG (B), "
        ".mli boundaries (C), Core_engine freeze (D)."
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
