#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT_DIR"

QUICK=0
FMT_CHANGED=0
FMT_FILES=()

while [[ $# -gt 0 ]]; do
  case "$1" in
    --quick)
      QUICK=1
      ;;
    --fmt-changed)
      FMT_CHANGED=1
      ;;
    --fmt-file)
      if [[ $# -lt 2 || -z "$2" ]]; then
        echo "Option --fmt-file requires a file path argument" >&2
        exit 2
      fi
      FMT_FILES+=("$2")
      shift
      ;;
    -h|--help)
      cat <<'EOF'
Usage: scripts/verify.sh [--quick] [--fmt-changed] [--fmt-file <path>]...

Local-only verification runner for Quadrille.
  --quick            Skip full `dune runtest` and `npm run build` (keep invariant
                     check, `dune build @check`, `test/rules/boundaries`, wire
                     fixture drift check, TS typecheck, and Node protocol
                     contract tests).
  --fmt-changed      Check ocamlformat on newly added .ml/.mli files (relative to
                     HEAD plus untracked files). Modified legacy files are skipped
                     while `(formatting disabled)` is active in dune-project.
  --fmt-file <path>  Check ocamlformat on a specific .ml/.mli file (repeatable).
EOF
      exit 0
      ;;
    *)
      echo "Unknown option: $1" >&2
      exit 2
      ;;
  esac
  shift
done

step() {
  printf '\n==> %s\n' "$1"
}

step "1. Repository invariants"
python3 tools/check_repo_invariants.py

step "2. OCaml typecheck & wire fixture generator build"
opam exec --switch=oxcaml -- dune build @check test/table_server/gen_wire_fixtures.exe

step "3. Wire fixture drift check"
_build/default/test/table_server/gen_wire_fixtures.exe \
  --check web/src/__tests__/ocaml_wire_fixtures.generated.ts

if [[ "$FMT_CHANGED" -eq 1 || "${#FMT_FILES[@]}" -gt 0 ]]; then
  step "4. OCamlformat check on new/specified .ml/.mli files"
  raw_fmt_targets=()
  if [[ "$FMT_CHANGED" -eq 1 ]]; then
    while IFS= read -r file; do
      [[ -n "$file" && -f "$file" ]] && raw_fmt_targets+=("$file")
    done < <(
      {
        git diff --name-only --diff-filter=A HEAD -- '*.ml' '*.mli'
        git ls-files --others --exclude-standard -- '*.ml' '*.mli'
      } | sort -u
    )
  fi
  if [[ "${#FMT_FILES[@]}" -gt 0 ]]; then
    for file in "${FMT_FILES[@]}"; do
      if [[ ! -f "$file" ]]; then
        echo "FAIL: --fmt-file target does not exist: $file" >&2
        exit 1
      fi
      raw_fmt_targets+=("$file")
    done
  fi

  fmt_targets=()
  if [[ "${#raw_fmt_targets[@]}" -gt 0 ]]; then
    while IFS= read -r file; do
      [[ -n "$file" ]] && fmt_targets+=("$file")
    done < <(printf '%s\n' "${raw_fmt_targets[@]}" | sort -u)
  fi

  if [[ "${#fmt_targets[@]}" -gt 0 ]]; then
    fmt_failed=0
    for file in "${fmt_targets[@]}"; do
      if ! opam exec --switch=oxcaml -- ocamlformat --check "$file"; then
        echo "FAIL: ocamlformat check failed on $file (run: opam exec --switch=oxcaml -- ocamlformat --inplace $file)" >&2
        fmt_failed=1
      fi
    done
    if [[ "$fmt_failed" -ne 0 ]]; then
      exit 1
    fi
    echo "OCamlformat passed on ${#fmt_targets[@]} file(s):"
    for file in "${fmt_targets[@]}"; do
      echo "  - $file"
    done
  else
    echo "No newly added .ml/.mli files to check (modified legacy files are skipped; use --fmt-file <path> to check a specific file)."
  fi
fi

if [[ "$QUICK" -eq 0 ]]; then
  step "5. OCaml test suite (dune runtest)"
  opam exec --switch=oxcaml -- dune runtest
else
  step "5. Rules engine AST & type boundaries (test/rules/boundaries)"
  opam exec --switch=oxcaml -- dune runtest test/rules/boundaries
fi

step "6. Web frontend verification"
cd "$ROOT_DIR/web"
if [[ ! -d node_modules ]]; then
  npm ci --prefer-offline || npm ci
fi
npm run typecheck
npm test
if [[ "$QUICK" -eq 0 ]]; then
  npm run build
fi

printf '\nAll verification checks passed.\n'
